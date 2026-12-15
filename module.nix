{ config, lib, pkgs, ... }:

let
  cfg = config.services.dwitter;
in {

  options.services.dwitter = {
    enable = lib.mkEnableOption "dwitter doc-to-feed-service";

    package = lib.mkOption {
      type        = lib.types.package;
      description = "The dwitter package. Use self.packages.\${system}.default from your flake.";
    };

    port = lib.mkOption {
      type    = lib.types.port;
      default = 8080;
    };

    dataDir = lib.mkOption {
      type    = lib.types.path;
      default = "/var/lib/dwitter";
    };

    initialDatabase = lib.mkOption {
      type        = lib.types.nullOr lib.types.path;
      default     = null;
      description = "Path to an existing dwitter.db to copy on first start (only if the target file does not yet exist).";
    };

    llmBackends = lib.mkOption {
      type        = lib.types.nonEmptyListOf lib.types.str;
      example     = [ "http://localhost:11434/v1,qwen3.5:4b-q4_K_M,concurrency=2" "http://gpu-a:8000/v1,Qwen/Qwen3-8B,concurrency=4" ];
      description = ''
        OpenAI-compatible servers, each "base_url,model[,concurrency=N][,reasoning_effort=VALUE]"
        (see the README).  Server-side settings (context length, ...) are
        configured on the server itself.
      '';
    };

    apiKeyFile = lib.mkOption {
      type        = lib.types.nullOr lib.types.path;
      default     = null;
      description = "File containing the API key sent as a Bearer token to every LLM backend.";
    };

    localConcurrency = lib.mkOption {
      type        = lib.types.ints.positive;
      default     = 2;
      description = "How many non-LLM tasks (text extraction, page rendering) run in parallel.";
    };

    ocrModel = lib.mkOption {
      type        = lib.types.str;
      default     = "glm-ocr:latest";
      description = "Vision model used to OCR scanned PDFs.";
    };

    embedModel = lib.mkOption {
      type        = lib.types.str;
      default     = "bge-m3";
      description = "Embedding model, for finding points by meaning (served by the first LLM backend).";
    };

    ownerPasswordFile = lib.mkOption {
      type        = lib.types.nullOr lib.types.path;
      default     = null;
      description = ''
        File containing the password (plain text, one line) of a built-in
        owner account named "owner", stored nowhere.  Without it, the owner
        account is created from /admin on first visit, with the setup code
        from the service's log (journalctl -u dwitter).
      '';
    };

    run = lib.mkOption {
      type        = lib.types.bool;
      default     = false;
      description = "Start with the pipeline running. By default it starts paused, and the owner resumes it from the admin panel; set this on a host nobody resumes by hand.";
    };

    private = lib.mkOption {
      type        = lib.types.bool;
      default     = false;
      description = "The feed only for those signed in: no public view.";
    };

    sources = lib.mkOption {
      type        = lib.types.listOf lib.types.str;
      default     = [ "dir:${cfg.dataDir}/_cache/docs" ];
      defaultText = lib.literalExpression ''[ "dir:''${dataDir}/_cache/docs" ]'';
      example     = [ "dir:/srv/papers" "s3://papers/inbox?endpoint=https://example.r2.cloudflarestorage.com&region=auto" "rss:https://example.org/feed.xml" ];
      description = ''
        Document sources, each "<kind>:<target>" (see the README): dir:PATH,
        s3://BUCKET[/PREFIX][?endpoint=URL&region=REGION&interval=SECONDS],
        rss:URL[#interval=SECONDS].
        S3 credentials come from AWS_ACCESS_KEY_ID / AWS_SECRET_ACCESS_KEY,
        e.g. via environmentFile.
      '';
    };

    environmentFile = lib.mkOption {
      type        = lib.types.nullOr lib.types.path;
      default     = null;
      description = "systemd EnvironmentFile for secrets such as AWS_ACCESS_KEY_ID / AWS_SECRET_ACCESS_KEY.";
    };

    extraArgs = lib.mkOption {
      type    = lib.types.listOf lib.types.str;
      default = [];
    };
  };

  config = lib.mkIf cfg.enable {
    users.users.dwitter = {
      isSystemUser = true;
      group        = "dwitter";
      home         = cfg.dataDir;
    };
    users.groups.dwitter = {};

    systemd.tmpfiles.rules = [
      "d '${cfg.dataDir}'             0750 dwitter dwitter -"
      "d '${cfg.dataDir}/_cache'      0750 dwitter dwitter -"
      "d '${cfg.dataDir}/_cache/docs' 0750 dwitter dwitter -"
      "d '${cfg.dataDir}/_cache/tmp'  0750 dwitter dwitter -"
    ];

    systemd.services.dwitter = {
      description = "Dwitter PDF-to-feed service";
      wantedBy    = [ "multi-user.target" ];
      after       = [ "network.target" ];

      path = [ pkgs.mupdf pkgs.poppler-utils ];  # mutool (render), pdftotext (text PDFs)

      preStart = lib.optionalString (cfg.initialDatabase != null) ''
        if [ ! -f "${cfg.dataDir}/dwitter.db" ]; then
          cp "${cfg.initialDatabase}" "${cfg.dataDir}/dwitter.db"
          chmod 640 "${cfg.dataDir}/dwitter.db"
        fi
      '';

      script =
        let
          args = lib.concatStringsSep " " (
            [
              "--port ${toString cfg.port}"
              "--data-dir ${cfg.dataDir}/_cache"
              "--db ${cfg.dataDir}/dwitter.db"
              "--ocr-model ${lib.escapeShellArg cfg.ocrModel}"
              "--embed-model ${lib.escapeShellArg cfg.embedModel}"
              "--local-concurrency ${toString cfg.localConcurrency}"
            ]
            ++ map (src: "--source ${lib.escapeShellArg src}") cfg.sources
            ++ map (b: "--llm-backend ${lib.escapeShellArg b}") cfg.llmBackends
            ++ lib.optional cfg.run "--run"
            ++ lib.optional cfg.private "--private"
            ++ cfg.extraArgs
          );
        in
        ''
          ${lib.optionalString (cfg.ownerPasswordFile != null)
            "export DWITTER_OWNER_PASSWORD=$(cat ${lib.escapeShellArg (toString cfg.ownerPasswordFile)})"}
          ${lib.optionalString (cfg.apiKeyFile != null)
            "export DWITTER_LLM_API_KEY=$(cat ${lib.escapeShellArg (toString cfg.apiKeyFile)})"}
          exec ${cfg.package}/bin/dwitter ${args}
        '';

      serviceConfig = {
        User             = "dwitter";
        Group            = "dwitter";
        WorkingDirectory = cfg.dataDir;
        Restart          = "on-failure";
        RestartSec       = "5s";
      } // lib.optionalAttrs (cfg.environmentFile != null) {
        EnvironmentFile  = cfg.environmentFile;
      } // {

        NoNewPrivileges = true;
        PrivateTmp      = true;
        ProtectSystem   = "strict";
        ReadWritePaths  = [ cfg.dataDir ];
      };
    };
  };
}

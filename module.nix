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

    ollamaUrl = lib.mkOption {
      type    = lib.types.str;
      default = "http://localhost:11434";
    };

    llmModel = lib.mkOption {
      type    = lib.types.str;
      default = "qwen3.5:4b-q4_K_M";
    };

    embedModel = lib.mkOption {
      type    = lib.types.str;
      default = "nomic-embed-text";
    };

    adminPasswordFile = lib.mkOption {
      type        = lib.types.nullOr lib.types.path;
      default     = null;
      description = "File containing the admin password (plain text, one line).";
    };

    paused = lib.mkOption {
      type    = lib.types.bool;
      default = false;
    };

    s3 = {
      bucket = lib.mkOption { type = lib.types.str; default = ""; };
      prefix = lib.mkOption { type = lib.types.str; default = ""; };
      url    = lib.mkOption { type = lib.types.str; default = ""; description = "Custom S3 endpoint URL (e.g. Cloudflare R2)."; };
      region = lib.mkOption { type = lib.types.str; default = "us-east-1"; };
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
              "--db ${cfg.dataDir}/dwitter.db"
              "--web-dir ${cfg.package}/share/dwitter/js/dist"
              "--ollama-url ${lib.escapeShellArg cfg.ollamaUrl}"
              "--llm-model ${lib.escapeShellArg cfg.llmModel}"
              "--embed-model ${lib.escapeShellArg cfg.embedModel}"
              "--watch-dir ${cfg.dataDir}/_cache/docs"
            ]
            ++ lib.optional cfg.paused "--paused"
            ++ lib.optionals (cfg.s3.bucket != "") [
                 "--s3-bucket ${lib.escapeShellArg cfg.s3.bucket}"
               ]
            ++ lib.optionals (cfg.s3.prefix != "") [
                 "--s3-prefix ${lib.escapeShellArg cfg.s3.prefix}"
               ]
            ++ lib.optionals (cfg.s3.url != "") [
                 "--s3-url ${lib.escapeShellArg cfg.s3.url}"
               ]
            ++ lib.optionals (cfg.s3.region != "us-east-1") [
                 "--s3-region ${lib.escapeShellArg cfg.s3.region}"
               ]
            ++ cfg.extraArgs
          );
        in
        ''
          ${lib.optionalString (cfg.adminPasswordFile != null)
            "export DWITTER_ADMIN_PASSWORD=$(cat ${lib.escapeShellArg (toString cfg.adminPasswordFile)})"}
          exec ${cfg.package}/bin/dwitter ${args}
        '';

      serviceConfig = {
        User             = "dwitter";
        Group            = "dwitter";
        WorkingDirectory = cfg.dataDir;
        Restart          = "on-failure";
        RestartSec       = "5s";

        NoNewPrivileges = true;
        PrivateTmp      = true;
        ProtectSystem   = "strict";
        ReadWritePaths  = [ cfg.dataDir ];
      };
    };
  };
}

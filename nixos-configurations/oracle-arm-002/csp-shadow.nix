{ pkgs, ... }:
let
  python = pkgs.python313.withPackages (ps: [ ps.requests ]);
  source = ./csp-shadow;
in {
  systemd.services.quant-csp-shadow = {
    description = "Frozen prospective weekly Deribit put-selling evaluation (public quotes only)";
    serviceConfig = {
      Type = "oneshot";
      DynamicUser = true;
      StateDirectory = "quant-csp-shadow";
      StateDirectoryMode = "0700";
      UMask = "0077";
      ExecStart = "${python}/bin/python ${source}/csp_shadow.py --home /var/lib/quant-csp-shadow --plan ${source}/csp-shadow-plan.json";
      TimeoutStartSec = 600;
      NoNewPrivileges = true;
      PrivateTmp = true;
      ProtectHome = true;
      ProtectSystem = "strict";
    };
  };
  systemd.timers.quant-csp-shadow = {
    wantedBy = [ "timers.target" ];
    timerConfig = {
      OnBootSec = "3m";
      OnCalendar = "*-*-* *:10:00 UTC";
      Persistent = true;
      Unit = "quant-csp-shadow.service";
    };
  };
}

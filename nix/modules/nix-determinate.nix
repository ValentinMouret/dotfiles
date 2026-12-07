# Hosts where the Nix daemon is owned by Determinate Nix instead of nix-darwin.
#
# nix-darwin must not manage /etc/nix/nix.conf there, so `nix.enable = false`
# and maintenance runs through launchd daemons instead of `nix.gc` /
# `nix.optimise`.
let
  nixProfileBin = "/nix/var/nix/profiles/default/bin";
in
{
  nix.enable = false;

  launchd.daemons = {
    nix-gc = {
      command = "${nixProfileBin}/nix-collect-garbage --delete-older-than 30d";
      serviceConfig = {
        RunAtLoad = false;
        StartCalendarInterval = [
          {
            Weekday = 7;
            Hour = 3;
            Minute = 15;
          }
        ];
        StandardOutPath = "/var/log/nix-gc.log";
        StandardErrorPath = "/var/log/nix-gc.log";
      };
    };
    nix-optimise = {
      command = "${nixProfileBin}/nix-store --optimise";
      serviceConfig = {
        RunAtLoad = false;
        StartCalendarInterval = [
          {
            Weekday = 7;
            Hour = 4;
            Minute = 15;
          }
        ];
        StandardOutPath = "/var/log/nix-optimise.log";
        StandardErrorPath = "/var/log/nix-optimise.log";
      };
    };
  };
}

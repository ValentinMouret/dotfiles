{ ... }:
{
  nixpkgs.hostPlatform = "aarch64-darwin";
  system.primaryUser = "valentinmouret";
  users.users.valentinmouret.home = "/Users/valentinmouret";
}

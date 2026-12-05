{ pkgs, lib, inputs, ... }:

let

  githubHosts = {
    home-manager.users.jmc.programs.ssh.settings."github.com" = {
      User = "git";
      IdentityFile = "~/Keys/ssh/id_ed25519";
    };
  };

  wallpaper = {
    imports = [ ../../desktop/random-wallpaper.nix ];
    services.randomWallpaper = {
      enable = true;
      wallpaperPath = "${inputs.wallpapers}/papes";
    };
  };

in
{
  imports = [
    ./hardware-configuration.nix
    ../../nixos/global.nix
    ../../nixos/fonts.nix
    githubHosts
    ../../desktop
  ];

  # hardware.parallels.package = unstable.linuxPackages_latest.prl-tools;

  programs.fish.enable = true;

  # sound.enable = true;
  # hardware.pulseaudio.enable = true;

  # Bootloader.
  boot.loader.systemd-boot.enable = true;
  boot.loader.efi.canTouchEfiVariables = true;

  networking.hostName = "dumpling"; # Define your hostname.

  services.timesyncd.enable = lib.mkForce true;
  services.automatic-timezoned.enable = true;

  networking.firewall.enable = false;

  services.xserver.enable = true;

  # Arch wiki says multiples of 96 work best
  # https://wiki.archlinux.org/title/HiDPI#X_Resources
  # services.xserver.dpi = 96 * 2;

  home-manager.users.jmc = { config, ... }: {
    imports = [
      wallpaper
    ];

    home = {
      stateVersion = "23.05";
    };
    programs.password-store.settings.PASSWORD_STORE_DIR = "/media/psf/Home/Passwords";

    programs.neovide.settings.font.size = 10.0;
    programs.alacritty.settings.font.size = 10;
    programs.niri.settings = {
      outputs."Virtual-1".scale = 2;
      layout = {
        gaps = 16;
        struts.left = 32;
        struts.right = 32;
      };
      window-rules = [
        {
          matches = [{ app-id = "Alacritty"; }];
          default-column-width.proportion = 0.333;
        }
        {
          matches = [{ app-id = "neovide"; }];
          default-column-width.proportion = 0.667;
        }
      ];
    };

    programs.firefox.enable = true;
    programs.firefox.configPath = "${config.xdg.configHome}/mozilla/firefox";

  };

  environment.systemPackages = with pkgs; [
    vim
  ];

  services.openssh.enable = true;

  system.stateVersion = "23.05";

}

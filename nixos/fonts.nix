{ pkgs, inputs, ... }:
{
  fonts = {
    enableDefaultPackages = true;
    packages = [
      pkgs.noto-fonts
      pkgs.noto-fonts-cjk-sans
      pkgs.noto-fonts-cjk-serif
      pkgs.noto-fonts-color-emoji
      pkgs.liberation_ttf
      pkgs.nerd-fonts.sauce-code-pro
      (inputs.dmmono.packages.${pkgs.stdenv.hostPlatform.system}.dm-mono-patched)
    ];
    fontconfig = {
      enable = true;
      defaultFonts = {
        emoji = [ "Noto Color Emoji" ];
        monospace = [
          "SauceCodePro Nerd Font Mono"
          "Noto Sans Mono"
          "Noto Sans Mono CJK JP"
        ];
        sansSerif = [
          "Noto Sans"
          "Noto Sans CJK JP"
        ];
        serif = [
          "Noto Serif"
          "Noto Serif CJK JP"
        ];
      };
    };
  };
}

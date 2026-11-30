{ config, lib, pkgs, ... }: let
  nds = "sudo darwin-rebuild switch --flake \"$HOME/.dotfiles/nix/nixos#macos-work\"";
in {
  # Home Manager needs a bit of information about you and the
  # paths it should manage.
  home.username = lib.mkForce "aparulek";
  home.homeDirectory = lib.mkForce "/Users/${config.home.username}";

  services.syncthing = {
    enable = lib.mkForce false;
  };

  programs.zsh = {
    shellAliases = {
      nds = lib.mkForce nds;
    };
  };

  programs.fish = {
    shellAbbrs = {
      nds = lib.mkForce nds;
    };
    shellInit = ''
      if test -d "$HOME/.dotfiles-work/bin"
        fish_add_path --global "$HOME/.dotfiles-work/bin"
      end
    '';
  };

  programs.kitty.settings = {
    # I need bigger fonts on macOS.
    font_size = "14.0";
    macos_option_as_alt = "yes";
  };
}

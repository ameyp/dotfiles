{ config, lib, pkgs, ... }: let
  nds = "sudo darwin-rebuild switch --flake \"$HOME/.dotfiles/nix/nixos#macos\"";
in {
  home.username = lib.mkDefault "amey";
  home.homeDirectory = lib.mkDefault "/Users/${config.home.username}";

  programs.zsh = {
    shellAliases = {
      nds = lib.mkDefault nds;
    };
    envExtra = ''
      [[ -f /opt/homebrew/bin/brew ]] && export PATH=$PATH:/opt/homebrew/bin:/opt/homebrew/sbin

      # Nix
      NIX_DAEMON="/nix/var/nix/profiles/default/etc/profile.d/nix-daemon.sh"
      if [ -e $NIX_DAEMON ]; then
        . $NIX_DAEMON
      fi
    '';
  };

  programs.fish = {
    shellAbbrs = {
      nds = nds;
    };
    shellInit = ''
      # Configure homebrew. Added to the tail of $PATH rather than to
      # fish_user_paths, which fish always prepends, so that nix-provided tools
      # win over a Homebrew formula of the same name.
      if test -f /opt/homebrew/bin/brew
        fish_add_path --path --append /opt/homebrew/bin
        fish_add_path --path --append /opt/homebrew/sbin
      end

      # Configure nix
      set -x NIX_DAEMON "/nix/var/nix/profiles/default/etc/profile.d/nix-daemon.fish"
      if test -f $NIX_DAEMON
        source $NIX_DAEMON
      end
    '';
  };

  services.syncthing = {
    enable = true;
    settings = {
      options = {
        relaysEnabled = false;
        urAccepted = -1;
        # Disabled until https://github.com/nix-community/home-manager/pull/6104 is merged.
        overrideDevices = false;
        overrideFolders = false;
      };
      devices = {
        "nixos44" = {
          id = "TIAM3PH-OTIFZ7P-Q5T6EMQ-AHFNE7U-H6MLRMX-EFSMRRI-PSTSUTE-PLFU4QF";
          addresses = ["tcp://syncthing.wirywolf.com:22000"];
        };
      };
      folders = {
        "/Users/amey/Denote" = {
          id = "quamc-7jxpj";
          devices = ["nixos44"];
        };
      };
    };
  };
}

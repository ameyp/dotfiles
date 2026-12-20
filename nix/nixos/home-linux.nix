{ config, lib, pkgs, ... }:

{
  # Home Manager needs a bit of information about you and the
  # paths it should manage.
  home.username = lib.mkDefault "amey";
  home.homeDirectory = lib.mkDefault "/home/${config.home.username}";
  home.packages = [
    pkgs.emacsAmeyWithPackages
  ];

  # Ghostty's Linux default copies a selection to PRIMARY only, so
  # Ctrl+Shift+V and Emacs yank (which read CLIPBOARD) miss it.
  # `clipboard` writes the selection to both.
  home.file."${config.xdg.configHome}/ghostty/config".text = lib.mkAfter ''
    copy-on-select = clipboard
  '';
}

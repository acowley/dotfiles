{ config, pkgs, lib, unstable, ... }:
let
  btop = pkgs.btop.override {
    cudaSupport = true;
  };

  # We move temporary files to ~/Downloads because the Firefox snap
  # can access that directory. This is used to view HTML emails from
  # notmuch in emacs.
  firefox-delayed = pkgs.writeShellScriptBin "firefox-delayed" ''
    persistent="$HOME/Downloads/.email-html-$$.html"
    cp "$1" "$persistent"
    # setsid detaches from Emacs's pty, whose SIGHUP would otherwise kill
    # these background jobs as soon as this script exits.
    setsid -f firefox "$persistent" >/dev/null 2>&1
    setsid -f sh -c "sleep 300 && rm -f '$persistent'" >/dev/null 2>&1
  '';

  # Valheim mods from Thunderstore. Server Devcommands should match the
  # copy on the beelink server (nixos-config/beelink-valheim.nix).
  bepinexValheim = pkgs.fetchzip {
    url = "https://thunderstore.io/package/download/denikson/BepInExPack_Valheim/5.4.2360/";
    extension = "zip";
    stripRoot = false;
    hash = "sha256-FIKKqR0OtjTbmGqgjOTVt3lvaUawErouAYXwFg8NTGs=";
  };
  serverDevcommands = pkgs.fetchzip {
    url = "https://thunderstore.io/package/download/JereKuusela/Server_devcommands/1.120.0/";
    extension = "zip";
    stripRoot = false;
    hash = "sha256-RSXHGvU00ktaILYOTyRL2e3Jy4X6W9ySvA5ptpugPjs=";
  };
in
{
  # programs.bash = {
  #   sessionVariables = {
  #     BORG_PASSCOMMAND="pass borg-nixos-hp";
  #     BORG_REPO="raspberrypi.local:/mnt/usbdrive/backups/nixos-hp";
  #   };
  # };

  programs.emacs = pkgs.lib.mkForce {
    enable = true;
    package = pkgs.myemacsPgtk;
  };

  home.packages = with pkgs; [

    # Having this available everywhere is handy for working with YAML files
    yaml-language-server
    emacs-lsp-booster
    wl-clipboard
    nix-gl-host
    mpv
    lieer
    notmuch
    google-cloud-sdk
    # gyroflow
    # davinci-resolve
    # (sunshine.override { cudaSupport = true; })
    # cloudcompare
    # ollama-cuda
    uv
    # unstable.goose-cli
    tmux
    byobu
    claude-code
    claude-agent-acp
    opencode2
    # omp
    btop
    firefox-delayed
    gh
    mmdr
    devenv
    pass-git-helper
    omp
  ];

  programs.mpv = {
    enable = true;
    config = {
      hwdec = "auto";
      keep-open = "always";
    };
  };

  programs.git.settings.credential.helper = "${pkgs.pass-git-helper}/bin/pass-git-helper";

  home.sessionPath = [
    "$HOME/.local/bin"
  ];

  home.sessionVariables = {
    BORG_PASSCOMMAND="pass borg-nixos-hp";
    BORG_REPO="raspberrypi.local:/mnt/usbdrive/backups/nixos-hp";
    OLLAMA_API_BASE = "http://127.0.0.1:11434";
  };

  # Fix an issue where Firefox won't open .shtml files. Emails may
  # involve such files. When one tries to open them with Firefox,
  # Firefox asks how to handle the file and suggests using Firefox
  # itself. When you click okay, the same dialog is presented in a new
  # tab. This website describes the problem and solving it by adding
  # this mime type association to SHTML files in a user ~/.mime.types
  # file that extends the system wide /etc/mime.types file.
  # http://tuxgraphics.org/npa/open-local-shtml-files-in-firefox/
  home.file.".mime.types" = {
    enable = true;
    text = "text/html shtml";
  };

  # Install mermaidx as a uv tool (idempotent; no-op when already installed).
  home.activation.mermaidx = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    run ${pkgs.uv}/bin/uv tool install mermaidx
  '';

  # md-render calls the Mermaid CLI with mmdc's options; translate the one
  # that differs (--backgroundColor -> -b) before running mermaidx.
  home.file.".local/bin/mmdc-mermaidx" = {
    executable = true;
    source = pkgs.writers.writePython3 "mmdc-mermaidx" { } ''
      import os
      import sys

      exe = "${config.home.homeDirectory}/.local/bin/mermaidx"
      args = ["-b" if a == "--backgroundColor" else a for a in sys.argv[1:]]
      os.execv(exe, [exe, *args])
    '';
  };

  # BepInEx must live in the Steam game directory, which Steam owns, so
  # copy it in rather than symlinking. Steam leaves unknown files alone on
  # update and verify. The game only loads it when the Steam launch options
  # are set to: ./start_game_bepinex.sh %command%
  home.activation.valheimMods = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    game="${config.home.homeDirectory}/.local/share/Steam/steamapps/common/Valheim"
    if [ -d "$game" ]; then
      # Store files are read-only, so replace rather than overwrite them.
      run cp -r --no-preserve=mode,ownership --remove-destination \
        ${bepinexValheim}/BepInExPack_Valheim/. "$game/"
      # BepInEx writes its config, cache, and logs under BepInEx/.
      run chmod -R u+w "$game/BepInEx" "$game/doorstop_libs"
      # The zip carries no exec bits.
      run chmod +x "$game/start_game_bepinex.sh"
      run install -Dm644 ${serverDevcommands}/ServerDevcommands.dll \
        "$game/BepInEx/plugins/ServerDevcommands.dll"
    fi
  '';
}

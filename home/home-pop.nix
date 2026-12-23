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

  puppeteerConfig = pkgs.writeText "mmdc-puppeteer-config.json" (builtins.toJSON {
    args = [ "--no-sandbox" "--disable-setuid-sandbox" ];
  });

  mmdc-wrapped = pkgs.symlinkJoin {
    name = "mermaid-cli-wrapped";
    paths = [ pkgs.mermaid-cli ];
    buildInputs = [ pkgs.makeWrapper ];
    postBuild = ''
      wrapProgram $out/bin/mmdc \
        --add-flags "-p ${puppeteerConfig}"
    '';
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
    ollama-cuda
    uv
    # unstable.goose-cli
    tmux
    byobu
    claude-code
    claude-agent-acp
    # omp
    btop
    firefox-delayed
    gh
    mmdc-wrapped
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
}

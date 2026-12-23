# Usage:
# nix build .#home.activationPackage
# result/activate
#
# Or:
# home-manager switch --flake .#serve
# or home-manager switch --flake .#home
# or home-manager switch --flake .#home-pop
# or home-manager switch --flake .#macos
{
  nixConfig = {
    extra-substituters = [ "https://cache.numtide.com" ];
    extra-trusted-public-keys = [ "niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g=" ];
  };
  inputs = {
    # Include git submodules (my-emacs) in this flake's source. Needs Nix >= 2.27.
    # Local edits there are used without committing, but new files must be
    # `git add`ed. After a fresh clone: git submodule update --init
    self.submodules = true;

    # Both channels are always available; each machine picks one with the
    # `channel` argument to mkHome in the outputs below. Only the inputs a
    # configuration uses get fetched.
    #
    # The home-manager branch must match the nixpkgs it is used with.
    # See https://github.com/nix-community/home-manager/issues/4483
    #
    # To try a local checkout without editing this file:
    #   home-manager switch --flake .#home-pop --override-input unstable path:$HOME/src/nixpkgs
    nixpkgs.url = "github:nixos/nixpkgs/nixpkgs-26.11";
    homeManager.url = "github:nix-community/home-manager/release-26.11";
    homeManager.inputs.nixpkgs.follows = "nixpkgs";

    unstable.url = "github:nixos/nixpkgs/nixpkgs-unstable";
    homeManagerUnstable.url = "github:nix-community/home-manager";
    homeManagerUnstable.inputs.nixpkgs.follows = "unstable";

    emacs-overlay.url = "github:nix-community/emacs-overlay";
    flake-utils.url = "github:numtide/flake-utils";
    # emacs-lsp-booster.url = "github:acowley/emacs-lsp-booster-nix";
    # emacs-lsp-booster.inputs.nixpkgs.follows = "nixpkgs";
    nix-gl-host.url = "github:numtide/nix-gl-host";
    llm-agents.url = "github:numtide/llm-agents.nix";
    mermaid-rs-renderer.url = "github:quangdang46/mermaid-rs-renderer";
    mermaid-rs-renderer.inputs.nixpkgs.follows = "unstable";
  };

  outputs = { self, nixpkgs, unstable, flake-utils, homeManager, homeManagerUnstable,
              emacs-overlay, nix-gl-host, llm-agents, mermaid-rs-renderer }:
    let my-latex = ../nix/mylatex.nix;
        my-emacs.overlay = import ../my-emacs/emacs.nix;
        channels = {
          stable = { nixpkgs = nixpkgs; homeManager = homeManager; };
          unstable = { nixpkgs = unstable; homeManager = homeManagerUnstable; };
        };
        mkHome = { extraImports,
                   channel ? "stable",
                   system ? "x86_64-linux",
                   homeDirectory ? "/home/acowley"
                 }:
          let chan = channels.${channel}; in
          chan.homeManager.lib.homeManagerConfiguration {
            pkgs = import chan.nixpkgs {
              inherit system;
              config = {
                allowBroken = true;
                allowUnfreePredicate = (_: true);
              };
              overlays = [
                  emacs-overlay.overlay
                  my-emacs.overlay
                  (final: prev: import my-latex final prev)
                  nix-gl-host.overlays.default
                  (final: prev: {
                    inherit (llm-agents.packages.${prev.stdenv.hostPlatform.system}) omp opencode2 claude-code claude-agent-acp;
                    # mmdc-compatible -b/--backgroundColor and -s/--scale, and the
                    # output format inferred from the output file's extension.
                    mmdr = mermaid-rs-renderer.packages.${prev.stdenv.hostPlatform.system}.default.overrideAttrs (o: {
                      patches = (o.patches or []) ++ [ ./mmdr-mmdc-flags.patch ];
                    });
                  })
                ];
            };
            modules = [./common.nix] ++ extraImports;
            extraSpecialArgs = {
              unstable = import unstable {
                inherit system;
                config = {
                  allowBroken = true;
                  allowUnfreePredicate = (_: true);
                };
                overlays = [
                  emacs-overlay.overlay
                  my-emacs.overlay
                  (final: prev: import my-latex final prev)
                ];
              };
              stable = import nixpkgs {
                inherit system;
                config = {
                  allowBroken = true;
                  allowUnfreePredicate = (_: true);
                };
              };
              # The nixpkgs this machine is built from, for the flake registry.
              inherit (chan) nixpkgs;
              inherit nix-gl-host;
            };
            # configuration = { pkgs, lib, ... }: {
            #   imports = [ ./common.nix ] ++ extraImports;
            #   # manual.manpages.enable = false;
            #   nixpkgs = {
            #     overlays = [
            #       emacs-overlay.overlay
            #       my-emacs.overlay
            #       (final: prev: import my-latex final prev)
            #     ];
            #     config = {
            #       # allowUnfree = true;
            #       allowUnfreePredicate = (_: true);
            #     };
            #   };
            # };
            # inherit system homeDirectory;
            # home.homeDirectory = homeDirectory;
            # username = "acowley";
            # stateVersion = "21.11";
          };
        mkLinux = channel: machine: mkHome {
          inherit channel;
          extraImports = [ ./linux.nix machine ];
        };
    in {
      homeConfigurations = {
        serve = mkLinux "stable" ./serve.nix;
        home = mkLinux "stable" ./home.nix;
        home-pop = mkLinux "unstable" ./home-pop.nix;
        macos = mkHome rec {
          channel = "stable";
          extraImports = [ (import ./macos.nix {
            unstable = import unstable { inherit system; };
          })];
          #system = "x86_64-darwin";
          system = "aarch64-darwin";
          homeDirectory = "/Users/acowley";
        };
      };
    } //
    flake-utils.lib.eachDefaultSystem (system: {
      legacyPackages = import nixpkgs {
        inherit system;
        overlays = [
          emacs-overlay.overlay
          my-emacs.overlay
          (final: prev: import my-latex final prev)
        ];
      };
      unstable = import unstable {
        inherit system;
        overlays = [
          emacs-overlay.overlay
          my-emacs.overlay
          (final: prev: import my-latex final prev)
        ];
      };
    });
}

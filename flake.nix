{
  description = "Aegis: A Comprehensive Personal Configuration Project";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";

    home-manager = {
      url = "github:nix-community/home-manager/master";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    emacs-overlay = {
      url = "github:nix-community/emacs-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.nixpkgs-stable.follows = "nixpkgs";
    };

    rex = {
      url = "https://pkgs.superlogical.com/rex/nix/preview.tar.gz";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # pi packages, used as local package paths (pi loads them in place, with
    # no install step). Pinned to a commit; bump the ref to update.
    pi-argo = {
      url = "github:sly2j/pi-argo/085f3d7e7bf86513a3c9cf64238c136a38be9c36";
      flake = false;
    };
    pi-powerline-footer = {
      url = "github:nicobailon/pi-powerline-footer/760f828b19349f7158409bf9f84259d9221c1784";
      flake = false;
    };
    # npm tarball; the fetcher strips its top-level package/ directory.
    pi-perplexity = {
      url = "https://registry.npmjs.org/pi-perplexity/-/pi-perplexity-0.4.0.tgz";
      flake = false;
    };
  };

  outputs = { nixpkgs, home-manager, emacs-overlay, rex, pi-argo, pi-powerline-footer, pi-perplexity, ... }:
    let
      baseModule = host: { pkgs, ... }: {
        home.stateVersion = "25.11";
        programs.home-manager.enable = true;
        news.display = "silent";

        home.packages = with pkgs; [
          bat
          (emacsWithPackagesFromUsePackage {
            config = ./emacs/init.el;
            package = emacs-nox;
            alwaysEnsure = true;
            extraEmacsPackages = epkgs: [
              (epkgs.treesit-grammars.with-grammars (g: with g; [
                tree-sitter-go
                tree-sitter-lua
                tree-sitter-nix
                tree-sitter-python
                tree-sitter-tsx
                tree-sitter-typescript
              ]))
            ];
          })
          fd
          gh
          glab
          nushell
          pi-coding-agent
          ripgrep
          zsh
        ];

        programs.direnv = {
          enable = true;
          nix-direnv = {
            enable = true;
          };
        };

        home.file = {
          ".zshrc".source = ./zsh/zshrc;
          ".zprofile".source = ./zsh/zprofile;

          ".gitconfig".source = pkgs.replaceVars ./git/gitconfig {
            userEmail = host.email;
          };
          ".gitignore".source = ./git/gitignore;

          ".config/emacs/init.el".source = ./emacs/init.el;
          ".config/emacs/early-init.el".source = ./emacs/early-init.el;
          ".config/emacs/skywave-theme.el".source = ./emacs/skywave-theme.el;
        };

      };

      # Shared configuration for macOS (aarch64-darwin) hosts.
      # `host` selects per-host configuration directories, e.g. pi/<host>/.
      mkDarwinHome = { host, username, email }: home-manager.lib.homeManagerConfiguration {
          pkgs = import nixpkgs {
            system = "aarch64-darwin";
            overlays = [ emacs-overlay.overlays.emacs ];
          };
          modules = [
            (baseModule { inherit email; })
            (import ./pi/home.nix { inherit host; sources = { inherit pi-argo pi-powerline-footer pi-perplexity; }; })
            rex.homeManagerModules.default
            ({ pkgs, ... }: {
              home.username = username;
              home.homeDirectory = "/Users/${username}";

              # On Darwin, this only installs the client. On linux,
              # both the client and server are present.
              programs.rex = {
                enable = true;
                sshGuard = false;
                config = ./rex/init.lua;
              };

              # macOS-only: run hidutil mapping at login (Caps Lock -> Backspace).
              launchd.agents.hidutil-capslock-backspace = {
                enable = true;
                config = {
                  ProgramArguments = [
                    "/usr/bin/hidutil"
                    "property"
                    "--set"
                    "{\"UserKeyMapping\":[{\"HIDKeyboardModifierMappingSrc\":0x700000039,\"HIDKeyboardModifierMappingDst\":0x70000002A}]}"
                  ];
                  RunAtLoad = true;
                  KeepAlive = false;
                };
              };
            })
          ];
        };

      # Containers are only built for linux architectures.
      linuxSystems = [ "aarch64-linux" "x86_64-linux" ];

      # Systems the repo itself is worked on from (dev shells).
      devSystems = [ "aarch64-darwin" ] ++ linuxSystems;
      forDevSystems = f: nixpkgs.lib.genAttrs devSystems
        (system: f nixpkgs.legacyPackages.${system});
    in
    {
      devShells = forDevSystems (pkgs: {
        default = pkgs.mkShellNoCC {
          packages = [
            home-manager.packages.${pkgs.stdenv.hostPlatform.system}.home-manager
            pkgs.nixfmt
            pkgs.nil
          ];
        };
      });

      homeConfigurations = {
        atlantis = mkDarwinHome {
          host = "atlantis";
          username = "sykloid";
          email = "shyam@sykloid.org";
        };

        anl = mkDarwinHome {
          host = "anl";
          username = "pcshyamshankar";
          email = "pcshyamshankar@anl.gov";
        };
      };
    };
}

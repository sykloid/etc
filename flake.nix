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
  };

  outputs = { self, nixpkgs, home-manager, emacs-overlay, rex, ... }:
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
      mkDarwinHome = { username, email }: home-manager.lib.homeManagerConfiguration {
          pkgs = import nixpkgs {
            system = "aarch64-darwin";
            overlays = [ emacs-overlay.overlays.emacs ];
          };
          modules = [
            (baseModule { inherit email; })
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
    in
    {
      homeConfigurations = {
        atlantis = mkDarwinHome {
          username = "sykloid";
          email = "shyam@sykloid.org";
        };

        anl = mkDarwinHome {
          username = "pcshyamshankar";
          email = "pcshyamshankar@anl.gov";
        };
      };
    };
}

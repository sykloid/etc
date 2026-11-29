{
  description = "Aegis: A Comprehensive Personal Configuration Project";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";

    home-manager = {
      url = "github:nix-community/home-manager/master";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    rex = {
      url = "https://pkgs.superlogical.com/rex/nix/preview.tar.gz";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs = { self, nixpkgs, home-manager, rex, ... }:
    let
      baseModule = host: { pkgs, ... }: {
        home.stateVersion = "25.11";
        programs.home-manager.enable = true;
        news.display = "silent";

        home.packages = with pkgs; [
          bat
          emacs-nox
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
          ".config/emacs/elpaca-bootstrap.el".source = ./emacs/elpaca-bootstrap.el;
          ".config/emacs/skywave-theme.el".source = ./emacs/skywave-theme.el;
        };

      };

      # Containers are only built for linux architectures.
      linuxSystems = [ "aarch64-linux" "x86_64-linux" ];
    in
    {
      homeConfigurations = {
        atlantis = home-manager.lib.homeManagerConfiguration {
          pkgs = nixpkgs.legacyPackages."aarch64-darwin";
          modules = [
            (baseModule { email = "shyam@sykloid.org"; })
            rex.homeManagerModules.default
            ({ pkgs, ... }: {
              home.username = "sykloid";
              home.homeDirectory = "/Users/sykloid";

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
      };
    };
}

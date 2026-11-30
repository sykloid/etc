# Home-manager module for pi's agent configuration.
#
# Generates ~/.pi/agent/settings.json from a shared base plus per-host
# overrides, plus optional per-host files: mcp.json (pi/<host>/mcp.nix) and
# argo.json for the pi-argo package (pi/<host>/argo.nix). The files are
# read-only links into the store: pi tolerates this (failed writes are caught,
# and changes then only last for the session), so Nix fully owns them.
#
# `sources` holds pinned package sources (flake inputs) for settings files.
{ host, sources }: { pkgs, lib, ... }:
let
  json = pkgs.formats.json { };

  base = import ./settings.nix { inherit pkgs lib sources; };
  over = import ./${host}/settings.nix { inherit pkgs lib sources; };

  # Packages are declared once, with their changelog version where they have
  # one, so `packages` and `extensionChangelogVersions` cannot drift. Each
  # entry is either
  #   { name = "pi-foo"; src = sources.pi-foo; }   a pinned source tree, or
  #   { source = "npm:pi-foo@1.2.3"; }             any other pi package source,
  # plus an optional `version` (see pi/settings.nix).
  #
  # A `src` package is linked to ~/.pi/agent/packages/<name> and referenced
  # as "packages/<name>": user-scope relative paths resolve from the agent
  # directory (package-manager.js, getBaseDirForScope). pi shows the source
  # string as the package's label, so this reads "packages/pi-foo" rather
  # than a store hash, and it stays stable when the pin changes.
  piPackages = (base.piPackages or [ ]) ++ (over.piPackages or [ ]);

  sourceOf = p: if p ? src then "packages/${p.name}" else p.source;

  # Must match pi's getSourcePackageKey (core/source-info.js) byte for byte:
  # JSON.stringify({ source, scope }) with that key order. builtins.toJSON
  # sorts keys, so the string is assembled by hand. Attribute names may not
  # carry store-path context, which a `source` string could have.
  packageKey = p: builtins.unsafeDiscardStringContext
    ''{"source":${builtins.toJSON (sourceOf p)},"scope":"user"}'';

  settings =
    lib.recursiveUpdate
      (builtins.removeAttrs base [ "piPackages" ])
      (builtins.removeAttrs over [ "piPackages" ])
    // {
      packages = map sourceOf piPackages;

      # pi records these on startup when they differ from the running versions
      # (modes/interactive/interactive-mode.js). Pinning them here means a
      # normal launch performs no writes against the read-only file.
      lastChangelogVersion = pkgs.pi-coding-agent.version;
      extensionChangelogVersions = lib.listToAttrs (map
        (p: lib.nameValuePair (packageKey p) p.version)
        (lib.filter (p: p ? version) piPackages));
    };

  packageLinks = lib.listToAttrs (map
    (p: lib.nameValuePair ".pi/agent/packages/${p.name}" { source = p.src; })
    (lib.filter (p: p ? src) piPackages));

  mcpFile = ./${host}/mcp.nix;
  argoFile = ./${host}/argo.nix;
in
{
  home.file = packageLinks // {
    ".pi/agent/settings.json".source =
      json.generate "pi-settings.json" settings;

    ".pi/agent/mcp.json" = lib.mkIf (builtins.pathExists mcpFile) {
      source = json.generate "pi-mcp.json" (import mcpFile { inherit pkgs lib; });
    };

    # pi-argo reads {"user": ...} from here (ARGO_USER overrides it). It only
    # writes the file from /argo-user, which is not needed with this in place.
    ".pi/agent/argo.json" = lib.mkIf (builtins.pathExists argoFile) {
      source = json.generate "pi-argo.json" (import argoFile);
    };
  };
}

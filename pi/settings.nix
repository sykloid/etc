# Base pi settings shared by all hosts. Per-host overrides live in
# pi/<host>/settings.nix and are merged over this (nested attrsets merge
# recursively; `piPackages` lists are concatenated).
{ sources, ... }:
{
  defaultThinkingLevel = "minimal";
  terminal.clearOnShrink = true;

  # Packages are pinned flake inputs, linked to ~/.pi/agent/packages/<name>
  # and loaded in place by pi (no install step, unaffected by PI_OFFLINE).
  # Bump a package by changing its input ref in flake.nix.
  #
  # `version` is the package's changelog version (its package.json version),
  # recorded in extensionChangelogVersions. Omit it for packages that ship no
  # changelog. Bump it together with the input ref.
  piPackages = [
    {
      name = "pi-powerline-footer";
      src = sources.pi-powerline-footer;
      version = "0.7.0";
    }
    {
      name = "pi-perplexity";
      src = sources.pi-perplexity;
    }
  ];
}

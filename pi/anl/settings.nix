# pi settings for the anl host, merged over pi/settings.nix.
{ sources, ... }:
{
  defaultProvider = "argo";
  defaultModel = "claudeopus55";
  defaultTools = [ "+codemode" ];
  hideThinkingBlock = false;
  powerline = "default";
  theme = "dark";

  piPackages = [
    # Argo gateway (ANL) provider: lists models live from <gateway>/v1/models,
    # with metadata from pi's built-in catalog. Username comes from
    # pi/anl/argo.nix. Flake input `pi-argo`, loaded in place: no install
    # step, so PI_OFFLINE does not block it. No changelog, so no `version`.
    {
      name = "pi-argo";
      src = sources.pi-argo;
    }
  ];
}

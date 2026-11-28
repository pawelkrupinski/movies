# Grafana's sops secrets and the environment file rendered from them, split out of grafana.nix by concept.
{ config, lib, ... }:

let
  cfg = config.fleet.grafana;
in
{
  config = lib.mkIf cfg.enable {
    # `$__file{}` READS THESE AT RUNTIME, so both must be readable by grafana and neither is ever
    # interpolated into a settings value -- `settings` is rendered into the world-readable store.
    # restartUnits on every secret: sops-nix writes a changed value to /run/secrets and nothing re-reads
    # it until the service restarts, so a rotation "deployed" with no restart changes nothing (found
    # 2026-10-09 on oauth2-proxy, running on September values). Restarts only when the VALUE changes.
    sops.secrets."grafana/secret-key" = { owner = "grafana"; mode = "0400"; restartUnits = [ "grafana.service" ]; };
    sops.secrets."grafana/admin-password" = { owner = "grafana"; mode = "0400"; restartUnits = [ "grafana.service" ]; };

    # THE TWO THAT GO THROUGH THE ENVIRONMENT INSTEAD, because Grafana's provisioning files expand
    # environment variables but have no `$__file{}`: the bot token lands in the Telegram contact
    # point. A `grafana/fly-token` sat beside it for the Fly datasource's `FlyV1` header until
    # 2026-09-04; the datasource is gone and so is the secret.
    #
    # NOTE THE ASYMMETRY WITH THE CHAT ID, which is the whole of gotcha (b) in the header. The bot
    # TOKEN is a secret and is non-numeric, so Grafana's environment expansion keeps it a string
    # and it can safely be a variable reference. The CHAT ID is not a secret and IS numeric, so the
    # same expansion re-types it to a number and Grafana exits at startup unable to unmarshal it --
    # which is why it is a quoted literal in grafana-contactpoints.yaml and does NOT appear here.
    # That is not an inconsistency; it is the two halves of one trap.
    sops.secrets."grafana/telegram-bot-token" = { owner = "grafana"; mode = "0400"; restartUnits = [ "grafana.service" ]; };

    # RENDERED INTO /run BY sops-nix, NEVER INTO THE STORE. Grafana reads this as an EnvironmentFile
    # and expands the name where the provisioning references it.
    sops.templates."grafana.env" = {
      owner = "grafana";
      content = ''
        TELEGRAM_BOT_TOKEN=${config.sops.placeholder."grafana/telegram-bot-token"}
      '';
    };
  };
}

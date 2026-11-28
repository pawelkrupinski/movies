# fleet.grafana option declarations, split out of grafana.nix by concept.
{ config, lib, pkgs, ... }:

{
  options.fleet.grafana = {
    enable = lib.mkEnableOption "Grafana";

    listenAddress = lib.mkOption {
      type = lib.types.str;
      default = config.fleet.privateAddress;
      defaultText = "config.fleet.privateAddress";
      description = ''
        THE PRIVATE ADDRESS. This Grafana can query every metric this fleet has; it is reached
        over the VPN or the private network, never from the internet. The Fly instance it replaces
        was public because on Fly there was no private alternative -- that was a constraint, not a
        preference, and it did not come across.
      '';
    };

    port = lib.mkOption {
      type = lib.types.port;
      default = 3000;
      description = "Grafana's own default. Kept in step with fleet.prometheus.grafanaPort by an assertion there.";
    };

    proxyAuth = lib.mkOption {
      type = lib.types.nullOr (lib.types.submodule {
        options = {
          enable = lib.mkEnableOption "trusting a front proxy to say who the visitor is";
          headerName = lib.mkOption {
            type = lib.types.str;
            default = "X-Auth-Request-Email";
            description = "The header the proxy puts the verified address in.";
          };
          whitelist = lib.mkOption {
            type = lib.types.str;
            description = ''
              The ONE address that header is believed from.

              ⚠️ THIS IS THE WHOLE SECURITY OF THE ARRANGEMENT. `auth.proxy` makes an ordinary
              request header into an identity, so anything able to reach Grafana's port can BE
              anyone by claiming to be them -- and this host's port is on the private subnet, which
              includes every pod k3s will ever schedule on these two machines. Naming the proxy's
              own address is what turns "anyone on the network" into "the process in front".
            '';
          };
        };
      });
      default = null;
      description = ''
        Accept an identity established by the reverse proxy instead of asking for a password.

        FOR THE CASE WHERE THE PROXY ALREADY CHECKED, and only that case: roles/google-sso.nix puts
        a Google sign-in in front of this vhost, so by the time a request arrives here the visitor
        has proven who they are to Google and been matched against an allow-list. A second login
        would be asking a question that has been answered.

        THE ADMIN PASSWORD KEEPS WORKING. `auth.proxy` adds a way in, it does not remove the
        existing one -- which matters because the front door is now something that can break
        independently of Grafana, and `adminPasswordFile` is what gets a person in over an ssh
        tunnel when it does.
      '';
    };

    rootUrl = lib.mkOption {
      type = lib.types.str;
      default = "http://monitoring-1.kinowo.internal:3000";
      description = ''
        What Grafana writes into the links it generates -- alert notifications above all, which is
        where a wrong value shows up: a Telegram alert whose "view rule" link points somewhere
        else is worse than one with no link, because it lands on an instance that may still be
        running and showing a different truth. The old value to watch for is kinowo-grafana.fly.dev,
        which is now nothing at all.
      '';
    };

    secretKeyFile = lib.mkOption {
      type = lib.types.str;
      default = config.sops.secrets."grafana/secret-key".path;
      defaultText = ''config.sops.secrets."grafana/secret-key".path'';
      description = ''
        Grafana's `security.secret_key`, from sops-nix.

        NOT DECORATIVE: it is the key Grafana encrypts the secrets in its own database with, and
        the historic default (`SW2YcwTIb9zpOOhoPsMm`) is a published constant. The provisioned
        Telegram contact point puts the bot token into grafana.db encrypted under it.

        Read through Grafana's `$__file{}` indirection rather than set as a value, so it never
        enters the world-readable store -- which is where `settings` would otherwise put it.
      '';
    };

    adminPasswordFile = lib.mkOption {
      type = lib.types.str;
      default = config.sops.secrets."grafana/admin-password".path;
      defaultText = ''config.sops.secrets."grafana/admin-password".path'';
      description = ''
        The admin password, from sops-nix, read with `$__file{}` for the same reason.

        THIS INSTANCE HAS NO ANONYMOUS ACCESS (see `settings` below), unlike the bitcashier one --
        the Fly deployment ran with `GF_AUTH_ANONYMOUS_ENABLED=false` and a real admin login, and
        that is carried rather than relaxed. Behind a private address it would be defensible to
        drop the login; it is not free, though, because "on the private network" includes every
        pod k3s will ever schedule on this box.
      '';
    };
  };
}

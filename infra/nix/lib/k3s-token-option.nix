# The `tokenFile` option both k3s roles declare: the path of the shared cluster token, sops-nix's.
# Each role passes the part of the description that is its own (why a path and never a value).
{ config, lib }: rest:
lib.mkOption {
  type = lib.types.str;
  default = config.sops.secrets."k3s/cluster-token".path;
  defaultText = ''config.sops.secrets."k3s/cluster-token".path'';
  description = "Path to the shared cluster token, from sops-nix.\n\n" + rest;
}

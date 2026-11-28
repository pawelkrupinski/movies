# The one disk layout every Hetzner host here shares: a BIOS/GPT disk with a 1 MiB EF02 partition for
# GRUB and an ext4 root on the rest. Each host's disko.nix names only its device (and says why that
# device is the right one).
device: {
  type = "disk";
  inherit device;
  content = {
    type = "gpt";
    partitions = {
      boot = {
        size = "1M";
        type = "EF02";
      };

      root = {
        size = "100%";
        content = {
          type = "filesystem";
          format = "ext4";
          mountpoint = "/";
        };
      };
    };
  };
}

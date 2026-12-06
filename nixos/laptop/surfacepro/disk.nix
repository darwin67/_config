{
  # DESTRUCTIVE when disko runs. Pin the inspected SSD, not a discovery-order
  # name such as /dev/nvme0n1. No existing Debian partition is preserved.
  disko.devices.disk.main = {
    type = "disk";
    device = "/dev/disk/by-id/nvme-KBG40ZNS128G_BG4A_KIOXIA_619PGWHRQQWL";
    content = {
      type = "gpt";
      partitions = {
        ESP = {
          size = "1G";
          type = "EF00";
          content = {
            type = "filesystem";
            format = "vfat";
            mountpoint = "/boot";
            mountOptions = [ "umask=0077" ];
          };
        };
        luks = {
          size = "100%";
          content = {
            type = "luks";
            name = "cryptroot";
            passwordFile = "/tmp/disk.key";
            settings = {
              allowDiscards = true;
              crypttabExtraOpts = [ "tpm2-device=auto" ];
            };
            content = {
              type = "filesystem";
              format = "ext4";
              mountpoint = "/";
            };
          };
        };
      };
    };
  };
}

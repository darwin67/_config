{
  inputs,
  ...
}:

{
  imports = [
    ../../common/desktop/conf.nix
    ../../common/desktop/pkg.nix
    inputs.nixos-hardware.nixosModules.common-cpu-intel
    inputs.nixos-hardware.nixosModules.common-gpu-intel
    inputs.nixos-hardware.nixosModules.common-pc-laptop
    inputs.nixos-hardware.nixosModules.common-pc-ssd
    inputs.disko.nixosModules.disko
    ./disk.nix
  ];

  # Inspected on the running Debian host: Surface Laptop Go (1st generation),
  # i5-1035G1, Intel graphics, AX201 Wi-Fi and RTL8153 USB Ethernet.
  # Use the stock kernel, not the tablet-oriented linux-surface kernel.
  nixpkgs.hostPlatform = "x86_64-linux";
  networking.hostName = "surfacepro";
  hardware.enableRedistributableFirmware = true;
  boot.initrd.availableKernelModules = [
    "nvme"
    "xhci_pci"
    "usb_storage"
    "usbhid"
    "sd_mod"
  ];
  boot.kernelModules = [ "kvm-intel" ];

  boot.loader.systemd-boot = {
    enable = true;
    configurationLimit = 5;
  };
  boot.loader.efi.canTouchEfiVariables = true;
  boot.initrd.systemd.enable = true;
  zramSwap.enable = true;

  # Keep the management adapter awake; retain normal desktop lid/suspend rules.
  services.tlp.settings.USB_AUTOSUSPEND = 0;
  services.tailscale = {
    enable = true;
    openFirewall = true;
  };
  services.openssh = {
    enable = true;
    settings = {
      PasswordAuthentication = false;
      KbdInteractiveAuthentication = false;
      PermitRootLogin = "no";
    };
    hostKeys = [
      {
        path = "/etc/ssh/ssh_host_ed25519_key";
        type = "ed25519";
      }
    ];
  };

  # Preserve Debian ownership when restoring home directories. Set a local
  # login password in the installer before reboot; neither account starts
  # with a blank password. SSH management remains key-only.
  users.users.darwin = {
    uid = 1001;
    group = "darwin";
    openssh.authorizedKeys.keys = [
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIM2fHGaT/V8fEpF6gZybUNATUOl1R2UATRnkH3Md6lYy homelab - darwin"
    ];
  };
  users.groups.darwin.gid = 1002;
  users.users.jli = {
    isNormalUser = true;
    uid = 1002;
    group = "jli";
  };
  users.groups.jli.gid = 1003;
  security.sudo.wheelNeedsPassword = false;
}

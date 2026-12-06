# Surface Laptop Go: staged desktop migration

Prepare and build on Framework; replace Debian only after explicit approval to
erase Surface's SSD. This installs the shared Framework Niri/Noctalia desktop,
not the homelab server profile. It is a remote reinstall with downtime, not a
zero-downtime conversion. No installation is triggered by merging this target.

## Target and recovery boundaries

Read-only inspection on 2026-12-06 confirmed:

| Item | Value |
| --- | --- |
| Machine | `surfacepro`, Surface Laptop Go, i5-1035G1, 8 GB RAM |
| Management | `darwin@10.0.0.47`, `~/.ssh/homelab`, passwordless sudo |
| Tailscale | `100.121.11.84`; unavailable in the RAM installer |
| Disk to erase | KIOXIA 128 GB, serial `619PGWHRQQWL` |
| Current disk | Encrypted Debian root on LVM; separate EFI and `/boot` |
| Firmware | UEFI, TPM 2.0, Secure Boot disabled |
| Host key | ED25519 `SHA256:yJwqMYKObUxMKvGTv/Lnw2P9xl/xNbOaPJQgDQQDgxw` |
| Power/network | AC connected, battery 100%, wired RTL8153 adapter |

Keep AC and Ethernet connected, the lid open, and someone available at the
screen with a recovery USB and the new disk passphrase. An installer networking
failure, failed TPM unlock, or broken first boot cannot be repaired through
Tailscale. This runbook does not provide early-boot SSH unlock or automatic
rollback to Debian. A data backup is not a bootable disk image; returning to
Debian requires reinstalling it and restoring data.

The pinned nixos-anywhere 1.13.0 disables SSH host-key verification internally.
Ordinary SSH commands below enforce it. Before each installer phase, verify the
host key, model, and SSD serial over the trusted wired network; stop on any
mismatch. This does not eliminate the installer's host-verification limitation.
Do not send recovery material over an untrusted or ambiguously routed network.

## 1. Prepare without interrupting Debian

Use one Bash session in this repository's `nix develop` shell, from the existing
checkout. The explicit `path:.` flake reference includes the prepared files.

```bash
set -euo pipefail
umask 077
identity=$HOME/_config/age.key
recipient=$(age-keygen -y "$identity")
work=$(mktemp -d /dev/shm/surfacepro-migration.XXXXXX)
trap 'rm -rf "$work"' EXIT
backup=$HOME/_config/.amp/in/artifacts/surfacepro-$(date +%Y%m%d-%H%M%S).tar.gz.age
ssh_opts=(-i "$HOME/.ssh/homelab" -o IdentitiesOnly=yes -o StrictHostKeyChecking=yes)

nix flake check path:. --no-update-lock-file
nix build path:.#nixosConfigurations.surfacepro.config.system.build.toplevel \
  path:.#nixosConfigurations.surfacepro.config.system.build.diskoScript --no-link
ssh "${ssh_opts[@]}" darwin@10.0.0.47 \
  'hostname; sudo -n true; lsblk -o NAME,SIZE,MODEL,SERIAL; cat /sys/class/dmi/id/product_name'

mkdir -p "$(dirname "$backup")"
ssh "${ssh_opts[@]}" darwin@10.0.0.47 \
  'sudo -n tar --numeric-owner --acls --xattrs -C / -czf - home root etc srv opt var/lib/tailscale' \
  | age -r "$recipient" -o "$backup"
age -d -i "$identity" "$backup" | tar -tzf - > "$work/manifest"
sha256sum "$backup" > "$backup.sha256"
```

Ensure `/.amp/in/` is locally ignored before writing the backup. Keep a copy of
the encrypted backup and its age identity off Surface. Review other application
state before erasure; the archive deliberately does not capture the entire
`/var/lib` or the disk. Tailscale is live during this snapshot: its recovery is
best-effort and may require `sudo tailscale up` after installation.

Stage only the host identity and home directories, not Debian's `/etc` or
service configuration. The account IDs match Debian. nixos-anywhere otherwise
copies extra files as root, so the install command explicitly restores home
ownership before Home Manager activation.

```bash
mkdir -p "$work/files"
install -d -m 0755 "$work/files/etc" "$work/files/etc/ssh" \
  "$work/files/var" "$work/files/var/lib"
age -d -i "$identity" "$backup" | tar --extract --gzip --same-permissions --file=- \
  --directory="$work/files" home etc/ssh/ssh_host_ed25519_key \
  etc/ssh/ssh_host_ed25519_key.pub var/lib/tailscale
for dir in home etc etc/ssh var var/lib; do
  test "$(stat -c %a "$work/files/$dir")" = 755
done
test "$(stat -c %a "$work/files")" = 700
test "$(stat -c %a "$work/files/etc/ssh/ssh_host_ed25519_key")" = 600
test "$(stat -c %a "$work/files/var/lib/tailscale")" = 700
ssh-keygen -lf "$work/files/etc/ssh/ssh_host_ed25519_key.pub"

# Enter a NEW, unique passphrase; do not reuse the homelab's shared passphrase.
read -r -s -p 'New Surface disk recovery passphrase: ' passphrase; printf '\n'
test -n "$passphrase"
printf %s "$passphrase" > "$work/disk.key"
unset passphrase
age -r "$recipient" -o "$backup.recovery.age" "$work/disk.key"
age -d -i "$identity" "$backup.recovery.age" | cmp - "$work/disk.key"
```

The restored `jli` account has no configured desktop password; set one separately
if needed. Framework's private keys, SOPS identity, and usage-provider API keys
are not copied. Provision desktop application sign-ins separately after login.
Before erasing, compare the restored home files with Home Manager's managed
paths; resolve any collisions in staging, keeping the originals in the encrypted
backup. Do not blindly overwrite existing personal configuration.

## 2. Approval gate: interrupt Debian, then erase the SSD

Stop here until the owner approves downtime and erasure of serial
`619PGWHRQQWL`, the backup/recovery files have verified, and console recovery is
available. Do not run `homelabs/scripts/install-host`: its identically named
`surfacepro` target installs a server and uses a different secret workflow.

First enter the RAM installer; this interrupts Debian but does not format it.
If Ethernet does not return, use the physical console or boot Debian again.

```bash
nixos-anywhere -i "$HOME/.ssh/homelab" --flake "path:$PWD#surfacepro" \
  --target-host darwin@10.0.0.47 --phases kexec

# The kexec image should preserve the existing SSH host key. Stop if it differs.
ssh "${ssh_opts[@]}" root@10.0.0.47 \
  'cat /sys/class/dmi/id/product_name; lsblk -o NAME,SIZE,MODEL,SERIAL; ls /sys/class/tpm'
```

Reconfirm the machine and exact SSD. The next command destroys Debian and its
old encryption keys, installs the prebuilt desktop, and deliberately omits the
reboot phase. Do not use the Tailscale address.

```bash
nixos-anywhere -i "$HOME/.ssh/homelab" --flake "path:$PWD#surfacepro" \
  --target-host root@10.0.0.47 --phases disko,install \
  --disk-encryption-keys /tmp/disk.key "$work/disk.key" \
  --extra-files "$work/files" \
  --chown /home/darwin 1001:1002 --chown /home/jli 1002:1003
```

## 3. Make the installed system reachable before rebooting

Set a local desktop login password interactively; it is not a disk passphrase
and is not stored in this repository. Enroll TPM unlock temporarily without
PCRs, as in the homelab procedure. Confirm enrollment and passphrase unlock
before removing the installer's temporary passphrase file.

```bash
ssh -t "${ssh_opts[@]}" root@10.0.0.47 'nixos-enter --root /mnt -c "passwd darwin"'
ssh "${ssh_opts[@]}" root@10.0.0.47 '
  set -eu
  device=/dev/disk/by-partlabel/disk-main-luks
  cryptsetup open --test-passphrase --key-file /tmp/disk.key "$device"
  systemd-cryptenroll --unlock-key-file=/tmp/disk.key \
    --tpm2-device=auto --tpm2-pcrs= "$device"
  cryptsetup luksDump "$device"
  test -s /mnt/etc/ssh/ssh_host_ed25519_key
  test -s /mnt/var/lib/tailscale/tailscaled.state
  rm /tmp/disk.key
'
# Reboot only after all preceding checks succeed.
ssh "${ssh_opts[@]}" root@10.0.0.47 'systemctl reboot'
```

## 4. Validate the real desktop, then bind TPM to PCR 7

Reconnect over the LAN as `darwin`, not root. Check that the running system is
NixOS, SSH retains its host key, Tailscale rejoins, and no important service has
failed. If Tailscale needs reauthentication, use the LAN to run `sudo tailscale
up`. Verify Niri login, keyboard/trackpad, Wi-Fi, audio, suspend/resume, and
display scaling at the physical screen; a successful build proves none of these.

```bash
ssh "${ssh_opts[@]}" darwin@10.0.0.47 '
  cat /etc/os-release
  systemctl --failed
  systemctl is-active sshd tailscaled greetd
  tailscale status
  sudo systemd-cryptenroll --unlock-tpm2-device=auto --wipe-slot=tpm2 \
    --tpm2-device=auto --tpm2-pcrs=7 /dev/disk/by-partlabel/disk-main-luks
'
```

Inspect the enrollment result, then perform a second supervised reboot to test
unattended disk unlock. PCR 7 with Secure Boot **off** does not authenticate the
operating system; this is convenience unlock, not Framework's enrolled
Lanzaboote/Secure Boot setup. Keep the recovery passphrase available for firmware
changes and defer Secure Boot enrollment to a separate, console-supervised task.

After validation, clone this repository on Surface and use
`sudo nixos-rebuild switch --flake path:/path/to/_config#surfacepro` for updates.
There are no homelab nightly upgrades or automatic reboots. Remove plaintext
staging files by exiting the preparation shell; retain the encrypted recovery
files until replacement backups have been verified.

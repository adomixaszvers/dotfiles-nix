My config for [home manager](https://github.com/nix-community/home-manager)

Here's a desktop on my laptop ![desktop](pic-full-210124-1312-23.png)

## Changing a password (works offline)

The accounts `adomas` and `root` on the workstations are managed by clan (`users`
service, instances `user-adomas` and `user-root` in `nixos/default.nix`). The password
hash of each account is a clan var per machine. Users are immutable
(`users.mutableUsers = false`), so `passwd` on a machine does **not** stick: the next
activation resets it from the var. Change it in this repository instead.

Nothing below needs the network or the Yubikey: `clan vars set` only encrypts (for the
machine's key and for my GPG key), and the machine decrypts its own secrets at boot.
It is enough to have this checkout and a dev shell that was built before
(`nix develop --offline`).

| Machine (`clan` name) | Hostname | Hash var |
|---|---|---|
| `adomo-t14` | t14 laptop | `user-password-adomas/user-password-hash`, `user-password-root/user-password-hash` |
| `adomo-nixos` | asus laptop | same |
| `adomo-pc-nixos` | pc | same |
| `adomas-jatuzis-nixos` | work laptop | same |
| `beelink` | server | `passwords/adomas`, `passwords/root` (no clan users service there) |

1. Enter the dev shell in this repository: `nix develop --offline`.
2. Hash the new password and store it (the value must be one line without a newline;
   piping into `clan vars set` avoids the multiline prompt):

   ```sh
   read -rs P && printf %s "$P" | mkpasswd -s | tr -d '\n' \
     | SOPS_PGP_FP=C120E76F97BBAB21F04B0B11F299EE66602E7FD1 \
       clan vars set adomo-t14 user-password-adomas/user-password-hash
   unset P
   ```

   Use `user-password-root/user-password-hash` for root. Repeat per machine; each
   machine has its own var, so passwords can differ.
3. Commit the changed files under `vars/` (`jj commit -m "..."`).
4. Apply it **on that machine** (it has to run there when offline), keeping a
   second root shell open: `nh os test .#adomo-t14`, check you can log in (`su -`
   or another TTY), then `nh os switch .#adomo-t14`.

Notes:

- The plain `user-password` var next to each hash is a placeholder (the real
  passwords were imported from the old sops files). Do not touch it; clan would
  otherwise generate a random passphrase for the account.
- The hash format comes from `mkpasswd -s` (yescrypt, `$y$...`); the older
  hashes on some machines are sha512 (`$6$...`), both work.
- Locked out after a wrong hash: pick the previous generation in the systemd-boot
  menu (it still has the old hash), log in, fix the var and switch again.
- The pi is not part of the clan; its passwords are still sops-nix files under
  `nixos/pi/secrets/`.

[![Cache 📝](https://github.com/etu/nixconfig/actions/workflows/cache.yml/badge.svg)](https://github.com/etu/nixconfig/actions/workflows/cache.yml)
[![Deploy 🚀](https://github.com/etu/nixconfig/actions/workflows/deploy.yml/badge.svg)](https://github.com/etu/nixconfig/actions/workflows/deploy.yml)
[![Format 🔎](https://github.com/etu/nixconfig/actions/workflows/format.yml/badge.svg)](https://github.com/etu/nixconfig/actions/workflows/format.yml)
[![Update ⬆️](https://github.com/etu/nixconfig/actions/workflows/update.yml/badge.svg)](https://github.com/etu/nixconfig/actions/workflows/update.yml)

# My NixOS configs

Personal NixOS configuration for multiple machines, managed with
[Nix Flakes](https://nixos.wiki/wiki/Flakes),
[home-manager](https://github.com/nix-community/home-manager),
[deploy-rs](https://github.com/serokell/deploy-rs) for remote deployments, and
[agenix](https://github.com/ryantm/agenix) for secret management. The flake
layout uses [blueprint](https://github.com/numtide/blueprint).

## Development

Enter the dev shell (defined in `devshell.nix`) for all tooling:

```sh
nix develop
# or, with direnv:
direnv allow
```

Common tasks are wrapped in the `Justfile` — run `just` to list all recipes.
Key groups: `build`, `deploy`, `format`, `format-check`, `updaters`, `nix`.

## Files and Directories in this repository

### `pubkeys.nix`

All SSH public keys for users and host systems — no secrets, just public keys.
Imported by `secrets-registry.nix` (to declare which hosts may decrypt each
secret) and by `modules/nixos/data/` (which exposes the keys as
`config.etu.data.pubkeys`). The `laptop-work-elis` SSH key is retained for a separately
managed device; this repository no longer configures that host. The
`macbook-air-elis` key is the user key on the nix-darwin MacBook Air M5 and is
part of `etu.computers` and the agenix `etu` key set. The `iphone-elis` key
(in `etu.phones`) only gets root access on the NixOS hosts, including the
`server-main-elis` initrd unlock; it has no user access, isn't a git allowed
signer and can't decrypt secrets. The file also holds the
Nix remote builder keys: `builders` (the MacBook's dedicated passphrase-less
builder key, used by `modules/darwin/base/nix/`) and `builderHostKeys` (the
base64-encoded host keys that Nix's `builders` setting requires).

### `flake.nix` and `flake.lock`

Main flake definition: inputs, blueprint wiring, deploy-rs nodes for the two
remotely-managed servers, and the live-iso package alias. Per-system outputs
are generated for `aarch64-darwin`, `aarch64-linux` and `x86_64-linux` only
(nixpkgs 26.11 dropped `x86_64-darwin`). nixpkgs is split by platform:
`nixpkgs` (`nixos-unstable-small`) for the NixOS hosts and `nixpkgs-darwin`
(`nixpkgs-unstable`, which waits for the darwin builds) for the MacBook, with
`nix-darwin` and `home-manager-darwin` following it. All other inputs follow
`nixpkgs` via `.follows` where possible. Key inputs: `agenix`, `blueprint`,
`deploy-rs`, `disko`, `emacs-overlay`, `home-manager`,
`home-manager-darwin`, `impermanence`, `ip-elis-nu`, `nix-darwin`,
`nixos-hardware`, `nixpkgs-darwin`, `nur`.

### `Justfile`

Task runner wrapping common `nix`, `deploy`, format, and update commands. Run
`just` to list everything. Notable recipes:

- `just build` / `just build-<hostname>` / `just build-all` — build hosts with `nom`
  (`just build` builds the current host, using its nix-darwin config on macOS)
- `just deploy-server-main-elis` / `just deploy-vps06`
- `just activate` — build and activate the current host locally (`darwin-rebuild`
  on macOS, `nixos-rebuild` on Linux)
- `just nix-fmt` / `just all-fmt-check` — format and lint checks
- `just update-all` — update flake inputs and all container image tags

### `hosts/`

#### `hosts/macbook-air-elis/`

MacBook Air M5 (`aarch64-darwin`) managed with
[nix-darwin](https://github.com/nix-darwin/nix-darwin) via
`darwin-configuration.nix`, which blueprint exposes as
`darwinConfigurations.macbook-air-elis`. The host file only sets the
hostname, platform, state version and a few `etu.*` options; everything else
comes from `flake.darwinModules.default` (see `modules/darwin/` below): Nix
settings and caches (with weekly garbage collection and daily store
optimisation), the git revision for `darwin-version`, dark mode, an auto-hiding Dock without recent apps, battery percentage and Bluetooth in the menu bar, Caps Lock remapped
to Control, faster key repeat, Touch ID for `sudo` (also inside tmux), the command line tools (including NUR tools), aspell and hunspell with English and Swedish dictionaries (for Emacs' flyspell),
Tailscale (`tailscaled` as a launchd daemon; log in once with
`sudo tailscale up`), Homebrew casks and formulae through nix-darwin's
`homebrew` module (Homebrew itself is installed once by hand from
<https://brew.sh>), fish (in `/etc/shells`; set as login shell once with
`chsh`), Emacs with its overlay and fonts, Claude Code, VS Code, OpenSCAD, the AeroSpace tiling
window manager (sway-like bindings on Alt, see `modules/darwin/graphical/aerospace`),
and the shared `emacs`, `fish`, `ghostty`, `git`, `htop` and `tmux`
home-manager modules (Ghostty uses the macOS `ghostty-bin` package there,
always starts fish and quits after its last window closes; git always signs
commits with the SSH key), ssh using the macOS ssh-agent with key
passphrases in the Keychain (loaded into the agent at login), and direnv with
nix-direnv. The host has no separate home-manager file: the darwin modules set
up home-manager for `etu.user.username` (including zsh and
`home.stateVersion` from `etu.stateVersion`), and host-specific settings are
`etu.*` options in `darwin-configuration.nix`.
The emacs module uses the native macOS `emacs` build on darwin (and the
terminal-only `emacs-nox` on Linux), and adds the Nix profiles to its PATH so `Emacs.app` launched
from Spotlight finds git and other tools instead of the Xcode stubs in
`/usr/bin`. Its `Emacs.app` starts Emacs as a separate process, like a
terminal would, so AeroSpace manages its windows. Bootstrap steps are in
the header of the configuration file; later changes are applied with
`just activate`. Since macOS cannot build `x86_64-linux` derivations locally,
Nix builds the NixOS hosts on `server-main-elis` from this machine (enabled
with `base.nix.remoteBuilds` in `darwin-configuration.nix`, backed by
`nix.buildMachines` in `modules/darwin/base/nix/` and a dedicated
passphrase-less key in `~/.ssh/nix-builder`, see `pubkeys.nix`), so
`just build-<server>` and `just deploy-<server>` work from the Mac too.
Built and cached in CI on a `macos-latest` (Apple Silicon)
runner alongside the NixOS hosts.

#### `hosts/server-main-elis/`

Home file server, deployed using `deploy .#server-main-elis`. Also the Nix
remote builder for the MacBook: it builds the `x86_64-linux` hosts (8 jobs,
`ssh-ng` with a dedicated key) so they can be built and deployed from macOS.
Primary ZFS backup target — pulls snapshots from configured backup sources via
syncoid. The NixOS manual and options reference are enabled on this host.
Its encrypted ZFS root is unlocked over SSH from the initrd,
which joins the tailnet as its own node, `server-main-elis-initrd`, so the
unlock also works from outside the LAN.

Runs a large collection of services:

- **Home automation**: Home Assistant, Mosquitto MQTT, zwavejs2mqtt (all via
  Podman containers)
- **Media stack**: Jellyfin, NZBGet, Sonarr, Radarr, Lidarr, Bazarr
- **Web services**: Nextcloud, Homepage dashboard, Nginx reverse proxy
- **Monitoring**: Beszel hub (collects from both servers) + Beszel agent
- **Infrastructure**: Sanoid (ZFS snapshots), Syncoid (pulls backups from
  configured systems), Cloudflare Tunnel for the public `*.elis.nu` sites,
  smartd, libvirtd, ACME/Let's Encrypt
- **Scheduled tasks**: SVTPlay playlist downloader (daily), empty-dirs cleaner
  (hourly)

#### `hosts/vps06/`

VPS running public-facing services, deployed using `deploy .#vps06`:

- **Forgejo** — git forge at `git.elis.nu`
- **Matrix Synapse** — homeserver for `elis.nu` at `matrix.elis.nu`, with
  Element Web at `element.elis.nu` and an IRC bridge. The `.well-known/matrix`
  files delegating `elis.nu` live in the blog repository (GitHub Pages)
- **Matomo** — web analytics at `matomo.elis.nu`
- **ip.elis.nu** — "what's my IP" service from the `ip-elis-nu` flake
  input (`ip.failar.nu` is a Cloudflare redirect rule to it)
- **Cloudflare Tunnel** — all the sites above are served through the host's
  own tunnel, so it has no HTTP(S) ports open (SSH for Forgejo goes to
  `vps06.elis.nu`)

#### `hosts/live-iso/`

If you're adventurous and want to run a clone of this configuration from a
live ISO (console only, without a graphical environment), it can be built
straight from GitHub, without cloning the repository:

```sh
nix build github:etu/nixconfig#packages.x86_64-linux.iso
```

The image ends up in `result/iso/`. Use `github:etu/nixconfig/<branch-or-rev>#…`
to build something other than the default branch. The ISO is only defined for
`x86_64-linux` (`flake.nix`), so the attribute names the system explicitly:
the shorter `#iso` is looked up for the machine you're on and isn't found on
other systems, such as macOS. Building it there needs an x86_64-linux remote
builder, which the MacBook already has (see `hosts/macbook-air-elis/`
above). From a clone, `just build-live-iso` builds the same attribute.

### `modules/`

Reusable NixOS and home-manager modules with custom options.

**`modules/nixos/`** — system-level modules for the servers and the live
ISO: `base`, `data`, `development` (git), `graphical` (only the font options
read by the Emacs module), `hacks`, `services`, `user`. There is no NixOS
desktop any more; the desktop is the nix-darwin MacBook. The shared NixOS and nix-darwin base modules blacklist the
compromised `Comodo AAA Services root` certificate (nss 3.131.1 removed the
also compromised `emSign ECC Root CA - G3` itself). The NixOS base packages
include Ghostty's `xterm-ghostty` terminfo, so ssh sessions from Ghostty work
even where `~/.terminfo` doesn't survive a reboot. Both base package
modules install the [uutils](https://uutils.org/) Rust rewrite of coreutils
for the shell: on NixOS with `lib.hiPrio` over GNU coreutils (system services
keep using GNU by store path), on macOS in place of the BSD tools. The other
uutils projects (sed and so on) aren't used yet.

**`modules/darwin/`** — nix-darwin modules, mirroring `modules/nixos/` and
its `etu.*` option names (so shared home modules reading `osConfig.etu.*`
work on macOS too): `base` (emacs, fish, homebrew, htop, nix with remote builds on
`server-main-elis`, packages, spell, ssh, system defaults,
tailscale, tmux), `development` (claude-code, direnv, git, vscode), `graphical` (AeroSpace, fdm-printing,
Ghostty, theme fonts), `user`.

**`modules/home/`** — user-level home-manager modules:
`emacs`, `fish`, `ghostty`, `git`, `htop`, `restow`, `tmux`, `vscode`.
`restow` updates `~/.dotfiles` and stows it into the home directory, on
nix-darwin hosts that set `etu.user.restow.enable`. The shared Git
module globally ignores common macOS filesystem artifacts (such as
`.DS_Store`) on Darwin. The Ghostty module enables copy-on-select.

### `secrets-registry.nix`, `agenix-rules.nix` and `secrets/`

Secrets managed with [agenix](https://github.com/ryantm/agenix), which
[age](https://github.com/FiloSottile/age)-encrypts files using the SSH public
keys of authorised users and hosts. Encrypted `.age` files are safe to commit.

`secrets-registry.nix` is the **single source of truth**: each secret is
defined once with its file path, optional agenix options (`owner`, `path`,
`symlink`), and the list of host keys allowed to decrypt it. Both
`agenix-rules.nix` (used by the agenix CLI) and `config.etu.data.ageModules`
(via `modules/nixos/data/`) are derived automatically from this registry.
Do not edit `agenix-rules.nix` by hand. This repository does not manage
Nextcloud administrator credentials.

### CI/CD (`.github/workflows/`)

Five workflows keep the repo healthy:

- **`format.yml`** — Nix fmt, yamllint, deadnix, statix and Justfile format (`just --fmt --check`) checks on every push/PR
- **`pull_request.yaml`** — builds dev shell, runs flake check, builds all hosts
  (NixOS hosts on Linux runners, the MacBook on a macOS runner)
- **`cache.yml`** — builds and caches all hosts (including the MacBook) to Cachix on pushes to `main`
- **`deploy.yml`** — deploys the two remote servers via deploy-rs after a push to `main`
- **`update.yml`** — scheduled PRs to update flake inputs and container image tags

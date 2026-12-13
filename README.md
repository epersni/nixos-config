# NixOS and Home Manager configuration

This flake manages NixOS systems and user settings with standalone Home Manager. Home Manager can also be used on another Linux distribution, such as Ubuntu, as long as Nix is installed and flakes are enabled.

## Repository layout

- `hosts/<computer>/` contains that NixOS machine's system and generated hardware configuration.
- `hosts/modules/` contains NixOS modules shared by the machines.
- `home/modules/` contains reusable Home Manager modules.
- `home/profiles/` composes those modules and sets account details for a Home Manager configuration.
- `flake.nix` maps NixOS and Home Manager output names to their configurations.
- `flake.lock` records the exact input revisions used by the flake.

Current outputs:

| Output | Configuration | Nixpkgs used |
| --- | --- | --- |
| NixOS | `desktop` | 24.05 |
| NixOS | `thinkpad` | 26.11 |
| Home Manager | `nicklas@desktop`, `nicklas@thinkpad` | 26.11 |

## Before using the flake

Install Nix and enable the `nix-command` and `flakes` experimental features. On an existing NixOS installation, check that they are enabled in the system Nix settings. On Ubuntu, install the Nix package manager first; Home Manager does not require the computer to run NixOS.

If flakes are not enabled for your user, add this to `~/.config/nix/nix.conf`:

```ini
experimental-features = nix-command flakes
```

## Apply a NixOS system configuration

Choose the name from `nixosConfigurations` in `flake.nix`:

```bash
sudo nixos-rebuild switch --flake .#thinkpad
```

For the desktop, use `.#desktop`. This command changes the operating system configuration and needs root access.

For a first NixOS installation, boot the installer, partition and mount the target filesystems, then generate a hardware config for that machine:

```bash
sudo nixos-generate-config --root /mnt
```

Use the generated `hardware-configuration.nix` in `hosts/<computer>/` and set that host's bootloader, hostname, filesystems, and `system.stateVersion`. Do not copy another computer's hardware config. Add the new host to `nixosConfigurations` in `flake.nix`, then install, for example:

```bash
sudo nixos-install --flake .#NEW_HOST
```

Replace `NEW_HOST` with the name added to `nixosConfigurations`.

## Apply a Home Manager profile

Home Manager is standalone here, so you can apply user settings independently of a NixOS rebuild. The current profiles are `nicklas@desktop` and `nicklas@thinkpad`:

```bash
nix run github:nix-community/home-manager/release-26.11 -- switch --flake .#nicklas@thinkpad
```

Use `.#nicklas@desktop` for the desktop profile. The first command runs Home Manager directly from its flake; after the profile is active, `home-manager switch --flake .#nicklas@thinkpad` can be used if the `home-manager` command is available in your user environment.

On Ubuntu, run the same Home Manager command as your normal user. Do not run `nixos-rebuild` there. The selected profile's `home.username` and `home.homeDirectory` must match the account on that computer. Add a profile and a corresponding `homeConfigurations` entry before using a new account or machine.

## Add a computer

For a NixOS computer, create `hosts/<computer>/configuration.nix` and its own `hardware-configuration.nix`, then add a `nixosConfigurations.<computer>` entry in `flake.nix` using the appropriate Nixpkgs input.

For user settings, add or reuse a file under `home/profiles/` and add a `homeConfigurations` entry. Each profile can import shared modules from `home/modules/` and set the account name and home directory for that machine. A non-NixOS computer needs only the Home Manager profile; it does not need a NixOS configuration.

## Update flake inputs

When changing input URLs or adding/removing inputs, regenerate the lock file with:

```bash
nix flake lock
```

To update the already declared inputs to newer revisions, use:

```bash
nix flake update
```

Review and commit `flake.lock` with the corresponding `flake.nix` change so the configuration remains reproducible.

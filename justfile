set shell := ["zsh", "-uc"]
flake := ".#" +`hostname | tr -d .`

default:
    just --list

print-flake:
    echo {{ flake }}

nix-packages-tree:
    nix-store -q --tree /nix/var/nix/profiles/per-user/${USER}/profile

hm-switch:
    nix develop -c home-manager switch --flake {{ flake }}

hm-config-setup:
    mkdir -p ~/.config/nix
    ln -sfn $(PWD)/config/nix/nix.conf ~/.config/nix/nix.conf

hm-bootstrap: hm-config-setup hm-switch

hm-firstrun: hm-config-setup
    nix-shell -p nixUnstable --command "nix --experimental-features 'nix-command flakes' develop -c home-manager switch --flake $(flake)"

hm-packages:
    nix develop -c home-manager packages

nix-gc-30d:
    nix-collect-garbage --delete-older-than 30d

# saves the most space
nix-nh-clean:
    nh clean user

nix-optimise-store:
    nix-store --optimise

nix-repair-store:
    nix-store --verify --check-contents --repair

nix-store-size:
    du -sh /nix/store

nix-install-unstable:
    nix-env -f '<nixpkgs>' -iA nixUnstable

nix-reg-pin-latest-nixpkgs:
    nix registry remove nixpkgs
    nix registry pin flake:nixpkgs

@_nix-flake-lock:
    nix flake lock

nixpkgs-update-flake: _nix-flake-lock
    nix flake update nixpkgs home-manager

nix-update-safe: nix-reg-pin-latest-nixpkgs
    ./bin/nixpkgs-update-safe.bb

# Refresh beads (br/bv) versions + source hashes from latest GitHub releases
bump-beads *args:
    ./bin/bump-beads.bb {{args}}

nix-update-safe-nixpkgs-only:
    ./bin/nixpkgs-update-safe.bb --nixpkgs-only

# Run nixpkgs-update-safe tests against mocked nix, git and just
nix-update-safe-test:
    #!/usr/bin/env bash
    bash scripts/nixpkgs-update-safe-test.sh

nix-remove-last-skip-commit:
    sed -i '$d' .nix-skip-commits

nix-check-format:
    alejandra --check .

nix-format:
    alejandra .

doom-update-flake: _nix-flake-lock
    nix flake update doom-emacs doom-modules

doom-update-sync: doom-update-flake hm-switch
    doom-sync-git

doom-trash-packages:
    trash ~/.emacs.d/.local/straight/

[doc("Wipe straight packages and fully resync, regenerating the envvar loader (-e) so GUI Emacs (Finder/Dock) picks up the nix PATH again.")]
doom-trash-resync: doom-trash-packages
    YES=1 FORCE=1 $HOME/.emacs.d/bin/doom sync -u -e

git-submodules:
    git submodule update --init

brew-bundle:
    brew bundle

nix-latest-git-version:
    curl -s https://raw.githubusercontent.com/NixOS/nixpkgs/master/pkgs/applications/version-management/git/default.nix | grep '^  version ='

save-space: nix-gc-30d nix-nh-clean
    brew cleanup
    doom gc

# Aaron's Dotfiles

From the repo root, use GNU Stow to link the files in `tilde/` into your home
directory. On Ubuntu, install it with `sudo apt install stow`.

```sh
stow --no-folding -t "$HOME" -nv tilde  # preview
stow --no-folding -t "$HOME" tilde      # install
```

`--no-folding` keeps directories like `~/.config` as real directories.
Review any conflicts before moving existing files aside and rerunning Stow.

Zsh loads `~/.zshrc.local` last for machine-specific settings.

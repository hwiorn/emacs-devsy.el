# emacs-devsy.el

Emacs interface for [devsy](https://devsy.sh) (and legacy [devpod](https://github.com/loft-sh/devpod)) devcontainer workspaces — built purely on Emacs 29.1+ built-ins with zero required external dependencies.

![emacs-devsy.el demo](demo.gif)

## Features

- **Dual Backend Support**: First-class `devsy` CLI support (`--result-format json`, snapshots, cross-provider restore) plus a compatibility adapter for legacy `devpod`.
- **TRAMP & `tramp-rpc` Integration**:
  - Custom `/devsy:<ws>:/path` and `/devpod:<ws>:/path` TRAMP methods (`tramp-direct-async-process` enabled).
  - Automatic [`emacs-tramp-rpc`](https://github.com/ArthurHeymans/emacs-tramp-rpc) bridge (`/rpc:<ws>.devsy:`) when `tramp-rpc` is installed, with seamless fallback.
  - Built-in OpenSSH alias support (`/ssh:<ws>.devsy:`, `/ssh:<ws>.devpod:`).
  - Dynamic TRAMP host completion for `devsy`, `devpod`, `ssh`, `scp`, `sshx`, and `rpc` (including `.devsy` and `.devpod` domains).
- **Emacs-Native Dashboard (`M-x devsy`)**:
  - Multi-view `tabulated-list-mode` dashboard (`1:Workspaces`, `2:Providers`, `3:Contexts`, `4:Snapshots`).
  - Always-pinned top command bar in the `header-line` that automatically hides while a `transient` menu is open.
  - Dired-style multi-marking (`m`, `d`, `u`, `U`, `K`, `x`) for bulk stop, delete, and volume cleanup.
- **Remote Switching, A → B Migration & Workspace Copy**:
  - Switch active providers/contexts immediately (`P`, `C`).
  - Migrate workspaces from Provider A to Provider B (`M`) via `snapshot` or `git-sync` (push → pull), with confirmed old-workspace/volume/snapshot/TRAMP cleanup.
  - Copy/clone workspaces (`Y` / `M-x devsy-copy-workspace`) to the same or another provider while keeping the source intact.
- **`devcontainer.json` Management (`D` / `M-x devsy-devcontainer`)**:
  - Locate, initialize, open, and edit `devcontainer.json` (`image`, `remoteUser`, `postCreateCommand`, `forwardPorts`, `remoteEnv`, `features`) with JSONC comment support and pretty-printed persistence.
  - Apply OCI templates (`devsy template apply`) and check outdated features (`devsy feature outdated`).
- **Optional Ecosystem Integrations** (auto-enabled when installed):
  - **Evil**: Native `normal` state keybindings in `*devsy*`.
  - **Consult**: `consult-devsy-workspaces` and `devsy-consult-workspace-source` for `consult-buffer-sources`.
  - **Embark & Marginalia**: `devsy-workspace` / `devsy-provider` completion categories, status annotations, and `embark-act` keymaps.
  - **Shells**: Auto-detects `vterm` → `eat` → `eshell`.

## Installation

### `use-package` (Emacs 29.1+)

```elisp
(use-package devsy
  :vc (:url "https://github.com/hwiorn/emacs-devsy.el" :rev :newest)
  :commands (devsy devsy-dispatch devsy-open devsy-migrate-workspace devsy-cleanup-workspaces)
  :custom
  (devsy-backend 'auto)           ; 'auto, 'devsy, or 'devpod
  (devsy-tramp-transport 'auto)   ; 'auto (prefer tramp-rpc), 'rpc, 'ssh, or 'method
  (devsy-show-command-bar t)      ; auto-hides while transient is active
  :config
  (devsy-tramp-enable))
```

### Optional: Consult buffer integration

```elisp
(with-eval-after-load 'consult
  (add-to-list 'consult-buffer-sources 'devsy-consult-workspace-source 'append))
```

## Keybindings (`*devsy*`)

| Key | Action |
|-----|--------|
| `?` | Open `devsy-dispatch` Transient menu |
| `RET` / `o` | Open workspace Dired via TRAMP (`auto`) |
| `r` / `h` | Open via `tramp-rpc` (`/rpc:`) / OpenSSH (`/ssh:`) |
| `p` / `t` | Open via `project-find-file` / Shell (`vterm`/`eat`/`eshell`) |
| `+` / `D` | Create / Up workspace / Manage `devcontainer.json` (`transient`) |
| `s` / `l` / `e` / `i` | Stop / Logs / Exec / Describe JSON |
| `M` / `Y` / `S` | Migrate (A → B) / Copy workspace / Create snapshot |
| `P` / `C` / `T` / `B` | Switch Provider / Context / TRAMP transport / Backend |
| `m` / `d` / `u` / `U` | Mark `*` / Flag `D` / Unmark / Unmark all |
| `K` / `x` | Cleanup & Prune menu / Execute marked actions |
| `1`..`4` / `TAB` | Switch views (`Workspaces`, `Providers`, `Contexts`, `Snapshots`) |
| `g` (`gr` in Evil) | Refresh |

## Development & Tests

```sh
make compile
make test
```

## License

GPL-3.0-or-later — Copyright (C) 2026 Tim Lee `<hwiorn@gmail.com>`.

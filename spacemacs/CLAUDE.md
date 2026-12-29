# CLAUDE.md

Personal Spacemacs configuration: the `.spacemacs` dotfile plus private layers extending upstream Spacemacs at `~/.emacs.d` (the `develop` branch of https://github.com/syl20bnr/spacemacs). Repo-wide deployment and stow rules are in `../CLAUDE.md`.

## Deployment

Only `.spacemacs` is stowed (to `~/.spacemacs`); nothing is symlinked into `~/.emacs.d`. The dotfile points Spacemacs back at this repo:
- `dotspacemacs-configuration-layer-path` → `~/proj/dotfiles/spacemacs/private/`
- `auto-completion-private-snippets-directory` → `~/proj/dotfiles/spacemacs/private/snippets/`
- the `:location` of the `merino-dark` entry in `dotspacemacs-themes` → `~/proj/dotfiles/spacemacs/themes/` (a directory string, as the maintainer describes in spacemacs#7373; `:location local` would mean `~/.emacs.d/private/local/`)

`private/`, `plans/`, `themes/`, `.claude/`, and `CLAUDE.md` are excluded from stow via `--ignore` in `scripts/stow.sh`.

## Layers

Layers follow Spacemacs conventions (`~/.emacs.d/doc/CONVENTIONS.org`). Each layer's `packages.el` lists the packages it owns. Read it rather than relying on a summary here. Personal functions use the `jpt/` prefix; layer-internal functions use `<layer-name>--`.

Active (see `dotspacemacs-configuration-layers` in `.spacemacs`; per-machine layers come from the untracked `~/.spacemacs.layers`, a list such as `(work)`, read in `dotspacemacs/layers` because `~/.spacemacs.local` loads too late to add layers):

- **personal**: `jpt/*` utilities (JWT decode, UUIDs, line manipulation, true/false toggle, unix timestamps, native-comp helper). Keybindings under `SPC o` (`SPC o t` text, `SPC o u` utilities, `SPC o p` projectile).
- **personal-devtools**: `mise`, `treesit-auto`, tree-sitter language sources, ts-mode links to the classic modes (extra parent, leader keys, and their `-local-vars-hook`, where layers start LSP; `-mode-hook` too for json/yaml), Projectile search path (`~/proj/`, depth 2).
- **personal-lsp**: no owned packages. `emacs-lsp-booster` advice; on-type formatting and indentation off (language tools like CIDER own that); Java: pinned JDT download URL, 4GB heap, autobuild off. Python uses ty (`python-lsp-server 'ty` in `.spacemacs`) with ruff as an lsp-mode add-on.
- **personal-magit**: Git at `/opt/homebrew/bin/git`; repo dirs `~/.emacs.d` and `~/proj/` (depth 4); Forge owned account `joetague`. consult-gh, consult-gh-embark and consult-gh-forge (pinned to melpa-stable in `user-init`) under `SPC o g` (`d` dashboard, `r`/`i`/`p`/`c` search repos/issues/PRs/code, `n` notifications, `a` switch `gh` account, `l`/`L` issues/PRs of a repo, `F` toggles `consult-gh-forge-mode`, off by default because it overrides Forge's token lookup). consult-gh loads on first use (it loads org and markdown-mode); clones go to `~/proj/`; previews only on `C-o` (they run `gh` synchronously). `consult-gh-favorite-orgs-list` differs per machine and lives in `~/.spacemacs.local`.
- **personal-org**: org files in `~/org/`, agenda files `learning.org` and `life.org`, custom agenda view `z` (org-super-agenda), weekly encrypted journal starting Monday, `:crypt:` entries GPG-encrypted. Babel languages load lazily on first src-block execution.
- **personal-shell**: rexel (Rex multiplexer sessions in ghostel buffers), consult-rexel, and a local `rexel-dashboard` of block program status, all under `SPC o r` and `C-c C-r`. `jpt/rexel-push` sends the region or a prompt to an agent's block. `alert` uses macOS notifications for ghostel's program-status alerts. evil-ghostel's ESC-routing toggle moves from `C-c C-r` (rexel's prefix in block buffers) to `C-c M-e` and `SPC m e`. The upstream `shell` layer owns ghostel, shell-pop and terminal-here: a later layer's `init-<pkg>` takes ownership, so this layer must not define `init-` functions or `:toggle`s for upstream packages.
- **personal-llm**: agent-shell and agent-shell-hq (`SPC $ a`), gptel and gptel-agent (`SPC $ g`), gptel-quick on Embark `?`, ob-gptel for org-babel. Backend is LM Studio: `personal-llm/refresh-lmstudio-models` fetches the model list from `personal-llm-lmstudio-base-url` (default `http://localhost:1234`). gptel pauses `window-purpose` while it runs (gptel issue #237).

Per machine (listed in `~/.spacemacs.layers` on the work laptop and the home laptop):

- **work**: work org-capture feedback templates and clocktable (from the former `work-org` layer; `work-org-*` variable names are obsolete aliases), `SPC o w f` opens `work-feedback-file`. consult-databricks (`SPC o d`) and consult-newrelic (`SPC o n`) from Joe's private repos: a checkout at `~/proj/<name>/` is used in place, otherwise quelpa clones `git@github.com:joetague/<name>.git` over SSH and installs only `<name>.el` (the test files need consult-cli-kit). CLIs come from `Brewfile.work`; profiles and the NRQL account go in `~/.spacemacs.local`.

Inactive (defined, not in the layer list):

- **dape**: Debug Adapter Protocol.
- **personal-lang-clojure**: Clojure tooling stubs (clj-deps-new, jet, clay).

## .spacemacs

Environment comes from `~/.spacemacs.env`, pinned in `dotspacemacs/user-env`. Without the pin the path depends on how Emacs was launched (Dock vs terminal). Regenerate it with `SPC f e E` after changing `zsh/.zprofile`. Changing `LSP_USE_PLISTS` also means trashing lsp-mode's elpa directory and restarting, so it reinstalls and recompiles with the new value (it must match `lsp-use-plists` in `personal-lsp`). `user-env` keeps `CC`/`LIBRARY_PATH` (emacs-plus owns those) and per-shell state (`PWD`, `__MISE_*`, starship and 1Password markers) out of the file; add new per-shell variables to that list.

Native compilation happens at package install, never at startup: `user-init` turns JIT off (`native-comp-jit-compilation nil`; JIT retried failed compiles on every launch, and Spacemacs silences the errors) and sets `package-native-compile t` (Spacemacs installs through `package-install`, so new and updated packages compile in the background). Maintenance:
- After an Emacs upgrade, run `SPC o u c` (`jpt/native-compile-packages`) once: the new build gets a fresh `~/.emacs.d/eln-cache/<version>-<hash>/`, and nothing else fills it with JIT off.
- After `brew upgrade gcc`/`libgccjit`, reinstall emacs-plus if compiles fail: its `native-comp-driver-options` hardcode `Cellar/gcc/<version>`, and its `Info.plist` `LIBRARY_PATH` holds the macOS-specific gcc target directory.
- Occasionally run `M-x native-compile-prune-cache` to drop `.eln` files left by old package versions.
- Check: `M-: (native-comp-function-p (symbol-function 'evil-normal-state))` returns `t` (use a function from a package that is already loaded: an autoload stub returns `nil`).

Most settings live in `dotspacemacs/user-config`, configured lazily with `with-eval-after-load`. `~/.spacemacs.local`, if present, is loaded at the end of user-config for machine-local overrides.

Key choices: vertico (compleseus) with nerd-icons; vim editing style; shell is ghostel with zsh via the upstream `shell` layer (`SPC a t s g`), with vterm support disabled; undecorated-round frames.

Theme and font match the Rex terminal: Menlo 12 Regular, and `merino-dark` in `themes/`, always dark whatever the macOS appearance. It is a Modus 5 derivative theme (`modus-themes-theme`, Modus built into Emacs 31) whose palette `modus-themes-generate-palette` derives from Rex's Merino Dark colours, copied from `Rex.app/.../SuperDesignTokens.bundle/.../themes.json`. The 16 ANSI colours are exact, so ghostel/rexel buffers look like Rex. Tweak colours with `merino-dark-palette-overrides`. The palette maths needs a GUI frame: in `--batch` it rounds to 8 colours, so check derived colours in a GUI `emacs -Q`.

## Conventions When Editing

- Tweaks to a Spacemacs-managed package go in the relevant `personal-*` layer's `config.el` inside `with-eval-after-load`, keeping `.spacemacs` lean.
- New packages go in the right layer's `packages.el` with a `<layer>/init-<package>` function using `use-package`.
- Layers that own no packages still keep `packages.el` with an empty list; their config lives in `config.el`.
- User keybindings go under `SPC o` in `personal/keybindings.el`.
- Secrets come from `auth-source` (`~/.authinfo.gpg`), never hardcoded.

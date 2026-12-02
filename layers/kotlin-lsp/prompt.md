Get a working Kotlin language server in Emacs for this Android project (plain Kotlin + Gradle Kotlin DSL, Android Gradle Plugin). My current Kotlin LSP setup is broken or incomplete. Diagnose it first, then fix it. I'm on Arch-based Linux (Garuda) and I use Spacemacs.

Spacemacs specifics: the config lives in `~/.spacemacs` (or `~/.spacemacs.d/init.el`). Check whether the `kotlin` and `lsp` layers are enabled in `dotspacemacs-configuration-layers`, and which backend the kotlin layer is set to. Put customizations in `dotspacemacs/user-config` or layer variables. Never edit files under `elpa/`, and don't fight the layer system with a parallel hand-rolled setup.

## 1. Diagnose before changing anything
Report what you find:
- Which Kotlin language server(s) are installed, and how. Check PATH for `kotlin-lsp`, `intellij-server`, `kotlin-language-server`, check pacman/AUR packages (`pacman -Qs kotlin`), and look in `~/.local`, `/opt` and `~/.emacs.d/.cache/lsp`.
- Which LSP client my Emacs config uses (`eglot` or `lsp-mode`), and which major mode handles `.kt` / `.kts` (`kotlin-mode` or `kotlin-ts-mode` plus whether the tree-sitter grammar is installed). Find my init files (`~/.emacs.d/init.el`, `~/.config/emacs/`, `early-init.el`, any `use-package` / straight / elpaca setup) and read the Kotlin- and LSP-related parts.
- Emacs version (`emacs --version`). Java versions available (`archlinux-java status`, `JAVA_HOME`).
- What actually fails. If possible, reproduce it headlessly or tell me exactly what to run and where to look: the `*EGLOT events*` buffer, or `*lsp-log*` / `*kotlin-ls*` / `lsp-workspace-show-log`.

## 2. Target setup
- Prefer JetBrains' official server (`Kotlin/kotlin-lsp` on GitHub: standalone zip, `bin/intellij-server`, symlinked onto PATH as `kotlin-lsp`). It's alpha, and Android Gradle Plugin support is marked experimental. Check `--help` for the actual stdio/transport flags rather than assuming them. Check the repo's `scripts/` folder for community editor setups.
- The old `fwcd/kotlin-language-server` is deprecated. Use it only as a fallback if the JetBrains server can't handle this Android project, and tell me if that's the case.
- Install the server into a user location (`~/.local/opt/kotlin-lsp` + symlink in `~/.local/bin`). Don't use sudo or install system packages without asking. If an AUR package is the better route, tell me the command instead of running it.
- Keep whichever LSP client I already use (eglot or lsp-mode). Don't switch me to the other one.
  - eglot: add or fix the `eglot-server-programs` entry for `kotlin-mode` / `kotlin-ts-mode`.
  - lsp-mode: check whether the installed lsp-mode has a client for the JetBrains server. If not, register one with `lsp-register-client` (stdio), and disable the old `kotlin-ls` client so the two don't conflict.
- Make sure `.kt` and `.kts` both get the Kotlin mode and start the server. Project root detection should land on the Gradle root (`settings.gradle.kts`).

## 3. Editing my config
- Back up every file before editing it (`<file>.bak-<date>`). Make the smallest change that works, in the style my config already uses (use-package or not, etc.). Show me the diff.
- Don't touch unrelated parts of my config. Don't add packages beyond what's needed (no company/corfu/flycheck changes unless they are part of the breakage).

## 4. Verify
- Open `app/src/main/java/.../MainActivity.kt` (or whatever the Kotlin source is) in a batch or daemon Emacs if feasible. Otherwise give me a short checklist. Confirm these work: the server starts, the Gradle import finishes (first import can take a while), go-to-definition works on an androidx symbol such as `WebView` or `WebViewAssetLoader`, and diagnostics appear for a deliberate type error.
- Finish with a short summary: what was wrong, what you changed (files and lines), how to update the server later, and anything you couldn't verify.

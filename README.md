# GOEDEV's EMACS CONFIG

My accessibility-first vanilla Emacs configuration for the terminal and the GUI. The minimum supported Emacs version is **31**.

Please **do not open** a pull-request for this repository. You can configure your editor from scratch like me, or start with a pre-configured Emacs distro if you're new:

- [Spacemacs](https://www.spacemacs.org/)
- [Doom Emacs](https://github.com/hlissner/doom-emacs)
- [Centaur Emacs](https://github.com/seagle0128/.emacs.d)
- [JCS Emacs](https://github.com/jcs-emacs/jcs-emacs)

## INSTALLATION

You need Emacs 31 or newer, `git`, `find`, and a C compiler to build the Markdown grammars.

If you are on Windows, define the `HOME` environment variable first:

```shell
HOME="%USERPROFILE%"
```

1. Move any existing configuration away. Emacs ignores `~/.config/emacs` if `~/.emacs`, `~/.emacs.el` or `~/.emacs.d` exists.

   ```shell
   ls -d ~/.emacs ~/.emacs.el ~/.emacs.d ~/.config/emacs   # what exists?
   mv ~/.config/emacs ~/.config/emacs.bak                  # repeat for each one
   ```

2. Clone this repository as your Emacs configuration:

   ```shell
   git clone https://github.com/gkmngrgn/emacs.d.git ~/.config/emacs
   ```

3. Install the packages and the Markdown grammars:

   ```shell
   emacs --batch -l ~/.config/emacs/early-init.el -l ~/.config/emacs/init.el -l markdown-ts-mode \
     --eval "(mapc #'treesit-install-language-grammar '(markdown markdown-inline))"
   ```

4. Check the result. It must print `OK`:

   ```shell
   emacs --batch -f package-activate-all -l ~/.config/emacs/early-init.el -l ~/.config/emacs/init.el \
     --eval "(and (require 'magit) (require 'consult) (treesit-ready-p '(markdown markdown-inline)) (message \"OK\"))"
   ```

To update, run `git -C ~/.config/emacs pull` and restart Emacs.

Language servers are optional. Install the one you need, then start it with `C-c l l`.

## REMOTE FILES AND CODING AGENTS

A local Emacs can edit files and use coding agents on a server. The agents keep working when Emacs exits.

1. Install [Herdr Core](https://github.com/herdrdev/herdr-core#install) (`hc`) on both machines, and the agents on the server. SSH must log in with a key.
2. Run `M-x ghostel-download-module` once.
3. Add the server with `C-c h m`, then `a`. Press `n` on it to start an agent.
4. After an Emacs restart, press `C-c h l` to find the agents again.
5. Open remote files as `/rpc:myserver:/path/to/file`. To connect these files with the server in the agent list, add this to `custom.el`:

   ```elisp
   (setopt herdrel-machine-tramp-alist '(("myserver" . "/rpc:myserver:")))
   ```

In an agent terminal:

- Copy: drag with the mouse, or press `C-c C-t`, select, then `M-w`.
- Paste: `C-y` for text, `C-c C-v` for an image.
- Delete: `C-w` for a word, `C-q C-u` for the line.
- Write a long message in an Emacs buffer: `C-c h C`, then `C-c C-c` to send.

On Windows, remote language servers also need `cat.exe` in `PATH`. Do not add the `usr\bin` directory of Git for that: its `gpg` breaks the package signature check.

## COPY & PASTE

Copy & paste in the terminal uses OSC 52, so your terminal emulator must support it.

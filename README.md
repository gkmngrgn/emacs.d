# GOEDEV's EMACS CONFIG

My accessibility-first, terminal-focused vanilla Emacs configuration. The minimum supported Emacs version is **31**.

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

## COPY & PASTE

Copy & paste in the terminal uses OSC 52, so your terminal emulator must support it.

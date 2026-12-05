# Ghosterm

A integrated terminal emulator for Steel-based [Helix editor](https://helix-editor.com/), powered by [libghostty-vt](https://lib.ghostty.org/vt/)

# Why

One long-standing feature request in Helix is an integrated terminal ([#1976](https://github.com/helix-editor/helix/issues/1976))

Several comments in this discussion describe why an integrated terminal can make an editor a more productive development environment.

## A portable development environment

> I want a setup that I can take to any OS, including config files, without having to worry about other tooling (as much as possible, since obviously LSP servers etc need to be installed separately). Recently I have had to do some dev work on Windows, and it has been impossible to bring the tmux + nvim setup I usually use on Linux to this environment. I have ended up setting neovim up with a toggle-able integrated terminal to fit this use case.

[Source](https://github.com/helix-editor/helix/issues/1976#issuecomment-1141340715)

## Seamless navigation from terminal output

> For example, I can run a linter, get some warnings with file paths and line numbers. Then focus on the path, press gf and I get a buffer opened for that file (and even exactly at that line). This is not something a multiplexer can do. And this is just one example.

[Source](https://github.com/helix-editor/helix/issues/1976#issuecomment-1316223463)

> Having the terminal directly in the editor would allow e.g. jumping to file specified in the terminal output (see my cursor at the screenshot). Pressing gf on cargo output and going to the right file automatically sounds pretty nice.

## Interactive REPLs

> Chiming in to mention that I love an integrated terminal in order to easily run a REPL.
In Neovim, I like to open a terminal split and run a REPL there (say Python, Julia, etc.) Then I visual select some code, and use the NeoTerm plugin to paste the selection straight into the terminal/REPL. This is a very (for me) productive workflow, that seems to not be possible in helix.

[Source](https://github.com/helix-editor/helix/issues/1976#issuecomment-1341706192)

## Run configurations

> I really like jetbrains "Run Configurations", where I just need to press Ctrl-F10 and my projects gets run/tested and with Ctrl-F9 I can even bring up the debugger automatically.

[Source](https://github.com/helix-editor/helix/issues/1976#issuecomment-2266816022)

## Floating terminals

> My personal favorite use case is a floating terminal that I can dismiss after I run a command and the pick up where I left off next time I need to run something.

[Source](https://github.com/helix-editor/helix/issues/1976#issuecomment-2698874729)

---

Most of these workflows can already be archived by using [WezTerm](https://wezterm.org/index.html), as described in my [previous article](https://quantonganh.com/posts/2023/08/19/turn-helix-into-ide/).

However, this introduces a dependency on a particular terminal emulator. What if you want to switch to another one?

With the release of [libghostty 1.0](https://mitchellh.com/writing/libghostty-1-0), I want to explore another approach: bringing terminal emulation directly into Helix.

That's how Ghosterm started.

# Requirements

Ghosterm requires:

- [libghostty-vt](https://lib.ghostty.org/vt/) for terminal emulation
- A [Steel-enabled Helix build](https://github.com/mattwparas/helix/blob/steel-event-system/STEEL.md)

## Build libghostty-vt from source

```sh
curl -LO https://release.files.ghostty.org/libghostty-vt/1.0.0/libghostty-vt-1.0.0.tar.gz
tar -xzf libghostty-vt-1.0.0.tar.gz
cd libghostty-vt-1.0.0
zig build -Doptimize=ReleaseFast --prefix "$HOME/.local"
```

Configure `pkg-config` to find the installed library:

```sh
export PKG_CONFIG_PATH="${HOME}/.local/lib/pkgconfig"
```

## Build Helix with Steel support

```
git clone -b steel-event-system https://github.com/mattwparas/helix.git
cd helix
cargo xtask steel  
```

# Installation

Install Ghosterm using `forge`:

```sh
forge pkg install --git https://github.com/quantonganh/ghosterm.hx.git
```

Load the plugin by adding the following line to `~/.config/helix/init.scm`:

```
(require "ghosterm/ghosterm.scm")  
```

# Usage

```
"Ghosterm commands"

":ghosterm                            Show this help"
":term [bottom|right|float] [cmd...]  Open terminal (and run command)"
":terminal ...                        Alias of :term"
":terminal-send-text [dir] <text>     Paste text into terminal"
":terminal-focus [dir]                Focus/unfocus terminal"
":terminal-toggle [dir]               Toggle terminal"
":terminal-cycle                      Cycle terminal tabs"
":terminal-copy-mode [dir]            Enter/exit copy mode"
":terminal-bottom-dock-size           Return bottom dock size"
":terminal-right-dock-size            Return right dock size"

"Keys (global)"
"Ctrl+/           Toggle bottom terminal"
"Ctrl+\\          Toggle right terminal"
"Ctrl+f           Toggle float terminal"
"Ctrl+] / Ctrl+5  Cycle to next visible terminal"
"Ctrl+[           Cycle to previous visible terminal"
"Ctrl+- / Ctrl++  Resize focused (bottom/right) terminal"
"Ctrl+t           New float tab (when float focused)"

"Keys (inside terminal)"
"Alt+n / Alt+p Next/prev tab"
"Alt+1..9      Select tab"
"Ctrl+x        Copy mode (hjkl, v/V, y, Esc)"
"Mouse         Click focuses; click file:line opens in editor"))
```

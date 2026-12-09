# Exile for Visual Studio Code

Syntax highlighting for `.exl` files, bracket pairs, and a problem matcher
named `exilc` that turns the compiler's `file:line:col: error: ...` lines
into squiggles and entries in the Problems panel.

## Install

Copy this directory into the editor's extensions directory and reload the
window (`Developer: Reload Window`):

```sh
cp -r editors/vscode-exile ~/.vscode/extensions/exile-lang.exile-0.0.1
# VS Code over WSL or SSH: ~/.vscode-server/extensions/ instead
```

## The problem matcher

A task that runs `exilc` names it, and the compiler's errors land in the
editor:

```json
{
  "label": "build",
  "type": "shell",
  "command": "./exilc --target host -o /tmp/prog prog.exl",
  "problemMatcher": "$exilc"
}
```

File names are read relative to the workspace folder, as `exilc` prints them
relative to the directory it runs in.

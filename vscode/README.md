# NGS for VS Code

Install from the repository: link this directory into the per-user extensions folder. At the repository root, while VS Code is running:

```
ln -s "$PWD/vscode" ~/.vscode/extensions/ngs
```

A link created while VS Code is closed is not picked up, not even at the next start.

To try it without installing, open a window with the extension loaded and a sample file (at the repository root):

```
code --extensionDevelopmentPath="$PWD/vscode" vscode/test/sample.ngs
```

Files ending in `.ngs`, and files whose first line is an `ngs` shebang, are highlighted, with `#` comment toggling, bracket matching, and auto-closing of brackets and quotes (quotes not at a command argument).

`syntaxes/ngs-builtins.tmLanguage.json` (stdlib types and methods) is generated: run `make update-syntax` at the repository root.

The grammar (`syntaxes/ngs.tmLanguage.json`) has had no proper human review. The reviews it had:

* AI agents, each with a fresh context:
    * one per topic: alignment with TextMate and VS Code conventions, errors, simplicity, tests, docs, design checked against `syntax.leg` and the TextMate docs, generated files, logical bugs, security, performance
    * comparisons with the Ruby, Python, Lua, C and shell grammars bundled with VS Code, and with `vim/syntax/ngs.vim`
* Tests: the cases in `test/cases.json`, and a scan of this repository's `.ngs` files
* Human: used in VS Code on a few NGS files

Tests use the tokenizer bundled with VS Code and are not run in CI. At the repository root, run VS Code's executable as Node:

```
ELECTRON_RUN_AS_NODE=1 VSCODE_EXECUTABLE vscode/test/tokenize.js vscode/syntaxes/ngs.tmLanguage.json check vscode/test/cases.json
```

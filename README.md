# eopengrok.el [![MELPA](https://melpa.org/packages/eopengrok-badge.svg)](https://melpa.org/#/eopengrok)

Search source code from Emacs with [OpenGrok](https://github.com/oracle/opengrok):
definitions, references, text, file names and commit history.

## Screenshots

Full text

<img src="https://raw.github.com/youngker/eopengrok.el/master/img/fulltext.png">

History

<img src="https://raw.github.com/youngker/eopengrok.el/master/img/history.png">

Custom, with `-o path -h 17893086`

<img src="https://raw.github.com/youngker/eopengrok.el/master/img/custom1.png">

Custom, with `-o date -p *java -f setpriority`

<img src="https://raw.github.com/youngker/eopengrok.el/master/img/custom2.png">

## Requirements

* Emacs 28.1
* Java 21
* Universal Ctags or Exuberant Ctags
* curl and unzip

[clj-opengrok](https://github.com/youngker/clj-opengrok) is downloaded to
`eopengrok/` in your `user-emacs-directory` when it is first needed.

## Installation

Install it from [MELPA](https://melpa.org/) with `M-x package-install RET eopengrok`,
and add key bindings to your init file:

```elisp
(global-set-key (kbd "C-c s i") #'eopengrok-create-index)
(global-set-key (kbd "C-c s d") #'eopengrok-find-definition)
(global-set-key (kbd "C-c s s") #'eopengrok-find-reference)
(global-set-key (kbd "C-c s t") #'eopengrok-find-text)
(global-set-key (kbd "C-c s f") #'eopengrok-find-file)
(global-set-key (kbd "C-c s h") #'eopengrok-find-history)
(global-set-key (kbd "C-c s c") #'eopengrok-find-custom)
(global-set-key (kbd "C-c s b") #'eopengrok-resume)
```

## Usage

1. Run `eopengrok-create-index` in the root directory of a project. Run it again
   to include later changes and commits.
2. Search from any file of the project. The closest `.opengrok` directory in the
   parent directories is used.

Command | Searches
--- | ---
`eopengrok-find-definition` | definitions of a symbol
`eopengrok-find-reference` | uses of a symbol
`eopengrok-find-text` | any text
`eopengrok-find-file` | file names
`eopengrok-find-history` | commits
`eopengrok-find-custom` | options of `clj-opengrok search`, e.g. `-f main -t c -o path`
`eopengrok-resume` | shows the last results again

Add `-R /path/to/project` to a custom search to search another project.

### Queries

OpenGrok matches whole words and ignores case in text and file names:

Query | Finds
--- | ---
`main` | the word `main`, but not `domain`
`mai*`, `*main*` | words starting with `mai` or containing `main`
`"re-find"` | names with a dash, in text searches only
`READ*` | files such as `README.md`, `READ` alone does not find them

### Results

Key | Function
--- | ---
<kbd>n</kbd> | show the next result
<kbd>p</kbd> | show the previous result
<kbd>RET</kbd> | jump to the result, or to the commit with Magit
<kbd>q</kbd> | quit

## Server

Searches go to a `clj-opengrok server` on 127.0.0.1, which avoids starting Java
every time. The first search starts it unless one is already running, and it
stops when Emacs exits. One server is enough for all projects. Use
`eopengrok-start-server` and `eopengrok-stop-server` to control it yourself.

## Customization

Variable | Default | Description
--- | --- | ---
`eopengrok-program` | `nil` | your own `clj-opengrok` instead of the downloaded one
`eopengrok-ignore-file-or-directory` | `nil` | replaces the files and directories ignored by default, e.g. `"out:*.o:*.jar"`
`eopengrok-server-port` | `7878` | port of the server
`eopengrok-abbreviate-filename` | `80` | length from which file names are abbreviated

See `M-x customize-group RET eopengrok` for all of them, including the faces.

## License

Copyright (C) 2026 Youngjoo Lee

Author: Youngjoo Lee <youngker@gmail.com>

This program is free software; you can redistribute it and/or modify
it under the terms of the GNU General Public License as published by
the Free Software Foundation, either version 3 of the License, or
(at your option) any later version.

This program is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with this program.  If not, see <http://www.gnu.org/licenses/>.

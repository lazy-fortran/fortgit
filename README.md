# fortgit

A git client written in Fortran on [FortUI](https://github.com/lazy-fortran/fortui).
The same program runs in a terminal, also over ssh, and in a window on the
desktop. Git runs in the background, so no command blocks the screen.

fortgit follows [lazygit](https://github.com/jesseduffield/lazygit) by Jesse
Duffield and its contributors: its panels, keys and way of working are
lazygit's, reimplemented in Fortran. Thanks to them for lazygit.

```sh
fortgit              # the repository of the current directory
fortgit path/to/repo
fortgit --tui        # always in this terminal
fortgit --gui        # always in a window
```

The panels are lazygit's: [1] the status (`✓ repo → branch`), [2] the working
tree, [3] the local branches, [4] the commits, [5] the stashes, and the main view
(0) with the selection's detail: the diff of a file, the log of a branch, or a
commit with its changes. Number keys, Tab or a click choose a panel, and
`j`/`k` or the arrow keys move the selection. `?` lists the keys.

| Keys | |
|---|---|
| Space | stage or unstage a file; check out a branch; pop a stash |
| a | stage or unstage all |
| c, C | commit with a message typed here, or in `$GIT_EDITOR`/`$VISUAL`/`$EDITOR` |
| e | edit the file in the editor |
| d | discard a file's changes, delete a branch or drop a stash (asks first) |
| s | stash the changes, untracked files included |
| n, m | new branch from the current one; merge the selected branch into it |
| A, y | amend the last commit with what is staged; copy a commit's hash |
| f, p, P | fetch, pull, push |
| r, q | refresh, quit |

The editor and `git commit` without a message take over the terminal and hand
it back when they end. A command that fails shows everything git said. Git runs
without a terminal, so a fetch or push that needs a password fails instead of
asking: an ssh agent or a credential helper provides it. The desktop window follows the FortUI theme
(`FORTUI_THEME=classic` or `fluent`).

## Build and test

```sh
fpm build
fpm test        # parsing, and the client driven by keys on a scratch repository
fpm install     # fortgit under ~/.local/bin
```

The tests run git in a temporary directory and need nothing else.

fortgit is an independent project, not affiliated with or endorsed by the
lazygit project.

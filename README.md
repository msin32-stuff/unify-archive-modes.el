# unify-archive-modes.el
Unified mark and extraction features for archive-mode and tar-mode.

`unify-archive-modes.el` adds a shared mark/extract command layer to Emacs' existing
`archive-mode` and `tar-mode`. It does not replace their readers or add an
external archive manager; it uses Emacs' built-in archive extraction functions.

## Install

Put `unify-archive-modes.el` somewhere on `load-path`, then add:

```elisp
(require 'unify-archive-modes)
```

The minor mode is enabled automatically when Emacs opens an archive in
`archive-mode` or `tar-mode`.

## Keys

| Key | Command | Meaning |
|---|---|---|
| `m` | `unify-archive-modes-mark` | Toggle mark on the entry at point |
| `A` | `unify-archive-modes-mark-all` | Mark all supported entries |
| `U` | `unify-archive-modes-unmark-all` | Clear marks |
| `X u` | `unify-archive-modes-unmark` | Unmark entry at point |
| `X x` | `unify-archive-modes-extract-marked` | Extract marked entries to `default-directory` |
| `X t` | `unify-archive-modes-extract-to` | Extract marked entries to a prompted directory |
| `X a` | `unify-archive-modes-extract-all` | Extract all supported entries to `default-directory` |
| `X A` | `unify-archive-modes-extract-all-to` | Extract all supported entries to a prompted directory |

Both modes use the package's own `✓` overlay marks. This keeps selection
behavior consistent, allows directory entries to be marked, and leaves native
`*` selection flags and `D` deletion flags untouched. Use the package's `X`
commands to operate on these marks; Emacs' native `C` command continues to use
its own native marking behavior.

## Programmatic commands

The extraction commands accept a directory argument when called from Lisp:

```elisp
(unify-archive-modes-extract-marked)
(unify-archive-modes-extract-to "/tmp/unpacked/")
(unify-archive-modes-extract-all)
(unify-archive-modes-extract-all-to "/tmp/unpacked/")
```

## Overwrite policy

`unify-archive-modes-overwrite-policy` controls existing files:

- `ask` (default): ask for each existing file; answering No skips that file.
- `overwrite`: replace existing files.
- `skip`: leave existing files untouched.

Destination symlinks and symlinked parent components are rejected. Archive
member names that are absolute or contain `..` path components are rejected.
TAR symbolic links are recreated only when their resolved targets remain
inside the extraction root. A conventional root directory entry such as `./`
is ignored. Existing directories are not chmod'ed to archive permissions;
permission bits are applied only to directories created by this package.

## Scope and limitations

- Non-TAR archive formats use Emacs' `archive-copy-file` implementation.
  Format support therefore follows the Emacs build and whatever helper
  executables the corresponding built-in `arc-mode` handler requires.
- TAR regular files, directories, symbolic links, and hard links are handled
  through `tar-mode`'s parsed descriptors and `tar-copy` for file contents.
- TAR device nodes, FIFOs, sparse/multivolume entries, and PAX/GNU metadata
  records are intentionally skipped.
- TAR hard links whose source was not extracted and does not already exist in
  the destination cause an error rather than silently producing a wrong file.
- `archive-mode`'s own extraction semantics apply to non-TAR formats; in
  particular, this package does not attempt to reinterpret format-specific
  symlink metadata. Its native `C` command does not read this package's overlay
  marks; use `X x` / `X t` for the unified marked-entry operations.

The code targets Emacs 28.1 and later. It was source-reviewed against the
Emacs `arc-mode.el` and `tar-mode.el` APIs; it has not been executed in an
Emacs process in this environment, so test it on a disposable archive before
using it on valuable data.

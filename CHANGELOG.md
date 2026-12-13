# Change Log
All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](http://keepachangelog.com/)
and this project adheres to [Semantic Versioning](http://semver.org/).


## [Unreleased]


## [1.9.0] - 2026-12-12
### Added
- `markdown-export` compiler that compiles Markdown to self-contained HTML
  with `pandoc` (GFM, browser rendered) mirroring the `org-export` compiler.
- Bundled GitHub Markdown style sheet (`flex-compile-markdown-export.css`)
  embedded by `markdown-export` when the `css-file` property is unset; set
  `css-file` to override or to the empty string for no styling.

### Changed
- Decouple Org export rendering from the `rend` program.  The `render-file'
  `open-file' option now calls the `flex-compiler-org-export-render' method,
  which defaults to opening the output with `browse-url-of-file'; override
  the method to render with another program (e.g. `rend').


## [1.8.1] - 2026-08-19
### Changed
- Fix Python REPL native start with setup race condition.


## [1.8.0] - 2026-07-23
### Changed
- Fix `clean` function binding and active compiler reset in the
  `with-flex-compiler` macro.
- Fix interactive command invocations in `command` compiler.
- Default to the command at point for the `command` compiler.


## [1.7.2] - 2026-07-16
### Added
- Support for remote script execution (via TRAMP).
- Support for eshell in `comint` compiler (now `shell` compiler).

### Changed
- Upgrade `buffer-manage` so compilers (`config-persistent` instances) recovery
  during un-persisting.  Library will load if a single compiler is not
  configured correctly or missing.
- Rename `comint` compiler to `shell`.


## [1.7.1] - 2025-12-17
### Added
- Option to restart REPLs with option `repl-restart` for every compile.


## [1.7.0] - 2025-11-23
### Added
- Macro `with-flex-compiler` to simplify compiler automation programmatically.


## [1.6.0] - 2025-04-11
### Added
- Script compiler: add Clojure mode for babashka.

### Changed
- Compatibility updates for customization.


## [1.5] - 2024-10-18
### Added
- Support for LaTeX PDF export in the `org-export` flex compiler.


## [1.4] - 2023-08-05
### Changed
- Better Common Lisp REPL startup flow.
- Integrate [zensols.showfile] into Org Mode export.


## [1.3] - 2023-05-23
### Changed
- Rename `slime` compiler to `lisp` for comparability with other compilers.
  For better or worse, compilers are named after the languages the compile
  rather than the system they use.


## [1.2] - 2023-05-22
### Changed
- Add Lisp with Slime interaction flex compiler.


## [1.1] - 2023-01-16
### Changed
- Bug fixes.
- Comint compiler uses faster make compiler like content prompting.
- Make compiler toggles previous target.


## [1.0] - 2022-02-04
### Added
- A Feature to the make compiler that will display the compilation buffer only
  on errors when configured to do so.


## [0.10] - 2021-12-03
### Added
- A *clean all* functionality for flex compilers (like `make`) that support
  it.  For the `make` compiler, this calls the `cleanall` target.

### Changed
- Version bump.


## [0.9] - 2021-09-14
### Added
- CLI compiler help and usage.

### Changed
- Refactor CLI compiler property lists.


## [0.8] - 2021-09-13
### Added
- Added interactive [Zensols action command line interface] `cli` compiler
  (`flex-compile-cli.el`).

### Changed
- Better markdown compiler documentation generation.


## [0.7] - 2020-12-17
Major refactoring: cleaned up compilation and *package-lint* warnings.

### Changed
- Upgraded to Emacs [zenbuild].
- Compat with recent *flycheck* and `package-lint`.
- Minor bug fixes.
- Script compiler now allows no arguments.


## [0.6] - 2020-05-06
### Added
- Adding [zenbuild].
- Add secondary run target to the make compiler.

### Changed
- Clear up `package-lint` warnings.
- Rename top level interactive functions to include `flex-compiler-do` as part
  of effort to reduce warnings.

### Warnings
- Check `custom.el` for old names and use `flex-compile-key-bindings` to bind
  keys to the correct functions.  See the `README.md` for more information.


## [0.5] - 2019-06-20
### Added
- New simple `comint' compiler.

### Changed
- Python and Clojure flex compiler bug fixes.


## [0.4] - 2019-06-17
### Added
- New configuration system that moves the responsibility out of the specific
  compilers for configuration.  Configuration meta data has been added to
  [Buffer Manage] and *flex compile* extends that frame work to configure each
  compiler.


## [0.3] - 2019-06-15
### Added
- Option to start REPLs and script/argument based compilers in a configured
  directory.

### Changed
- Refactoring of persistent framework to be more inline with `config-manage`
  dependency.

### Removed
- Support for Scala.  After the major refactoring it's non-trivial to retrofit
  it to the new framework and I'm currently no longer writing Scala.  I'm glad
  to work with anyone willing to do this work.


## [0.2] - 2017-11-07
### Added
- Added [Choice Program] compiler.

### Changed
- Fixed `buffer-manage` clobbering with compile warning issues.


## [0.1] - 2017

### Added
- Choice program compiler.
- Fixed compiler configuration merge with new registered compilers bug.

### Changed
- More documentation.
- Optionally prompt for evaluate form using `flex-compile-eval`.  Before this
  function would obligate the user to provide a confirmed for to execute.
- Fix native order for the Python compiler setup on compile.

## [0.1] - 2017-09-17
First major release.


[Unreleased]: https://github.com/plandes/flex-compile/compare/v1.9.0...HEAD
[1.9.0]: https://github.com/plandes/flex-compile/compare/v1.8.1...v1.9.0
[1.8.1]: https://github.com/plandes/flex-compile/compare/v1.8.0...v1.8.1
[1.8.0]: https://github.com/plandes/flex-compile/compare/v1.7.2...v1.8.0
[1.7.2]: https://github.com/plandes/flex-compile/compare/v1.7.1...v1.7.2
[1.7.1]: https://github.com/plandes/flex-compile/compare/v1.7.0...v1.7.1
[1.7.0]: https://github.com/plandes/flex-compile/compare/v1.6.0...v1.7.0
[1.6.0]: https://github.com/plandes/flex-compile/compare/v1.5...v1.6.0
[1.5]: https://github.com/plandes/flex-compile/compare/v1.4...v1.5
[1.4]: https://github.com/plandes/flex-compile/compare/v1.3...v1.4
[1.3]: https://github.com/plandes/flex-compile/compare/v1.2...v1.3
[1.2]: https://github.com/plandes/flex-compile/compare/v1.1...v1.2
[1.1]: https://github.com/plandes/flex-compile/compare/v1.0...v1.1
[1.0]: https://github.com/plandes/flex-compile/compare/v0.10...v1.0
[0.10]: https://github.com/plandes/flex-compile/compare/v0.9...v0.10
[0.9]: https://github.com/plandes/flex-compile/compare/v0.8...v0.9
[0.8]: https://github.com/plandes/flex-compile/compare/v0.7...v0.8
[0.7]: https://github.com/plandes/flex-compile/compare/v0.6...v0.7
[0.6]: https://github.com/plandes/flex-compile/compare/v0.5...v0.6
[0.5]: https://github.com/plandes/flex-compile/compare/v0.4...v0.5
[0.4]: https://github.com/plandes/flex-compile/compare/v0.3...v0.4
[0.3]: https://github.com/plandes/flex-compile/compare/v0.2...v0.3
[0.2]: https://github.com/plandes/flex-compile/compare/v0.1...v0.2
[0.1]: https://github.com/plandes/flex-compile/compare/772d70f...v0.1

<!-- links -->
[Choice Program]: https://github.com/plandes/choice-program
[Buffer Manage]: https://github.com/plandes/buffer-manage
[zenbuild]: https://github.com/plandes/zenbuild
[Zensols action command line interface]: https://plandes.github.io/util/doc/command-line.html
[zensols.showfile]: https://github.com/plandes/showfile

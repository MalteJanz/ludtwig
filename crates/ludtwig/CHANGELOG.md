# NEXT-VERSION

- [#57](https://github.com/MalteJanz/ludtwig/issues/57) Added the opt-in `twig-prefer-shopware-include` rule.
  Enable it in `active-rules` to suggest `sw_include` and fix Twig `include` tags in Shopware templates.

# v0.15.0

- [#204](https://github.com/MalteJanz/ludtwig/issues/204) [BREAKING] Removed `html-attribute-name-kebab-case`
  rule to prevent unsafe HTML attribute renames such as `tabIndex` to `tab-index` and `viewBox` to `view-box`.
  Please remove this rule from `active-rules` in your config file.

# v0.14.0

- Validate HTML tag fragments with the `html-tag-fragments` rule instead of parser errors.
- Avoid whitespace fixes inside split whitespace-sensitive tags.
- Add the `twig-no-break` rule to suggest native Twig alternatives to `{% break %}`.
- Do not rewrite the static part of a dynamic HTML attribute name.
- Do not report duplicate IDs in mutually exclusive Twig `if` branches.

# v0.13.0

- [#149](https://github.com/MalteJanz/ludtwig/issues/149) Fixed indentation being incorrectly modified inside `<script>`
  and `<style>` tags by treating them as trivia-sensitive (like `<pre>` and `<textarea>`)
- [#62](https://github.com/MalteJanz/ludtwig/issues/62) Added new rule `html-duplicate-id` to report duplicate `id`
  attribute values in the same file
- [#61](https://github.com/MalteJanz/ludtwig/issues/61) Added new rule `twig-variable-definition-naming` to enforce
  camelCase for twig variable definitions in `{% set %}` and `{% for %}` tags or SCREAMING_SNAKE_CASE for constant
  definitions
- [#65](https://github.com/MalteJanz/ludtwig/issues/65) Added new rule `twig-valid-filter` to validate twig filter names
  against a configurable allowlist
- [#66](https://github.com/MalteJanz/ludtwig/issues/66) Added new rule `twig-valid-test` to validate twig test names
  (used with `is` / `is not`) against a configurable allowlist
- [#67](https://github.com/MalteJanz/ludtwig/issues/67) Added new rule `twig-valid-function` to validate twig standalone
  function names against a configurable allowlist
- Added new `[twig]` configuration section with `valid-filters`, `valid-tests`, and `valid-functions` lists
  (pre-populated with Twig 3.x built-ins; Symfony and Shopware extensions commented out)

# v0.12.0

- Bumped version of `ludtwig-parser` to `0.9.0`
- Adjusted docker build and release process:
    - the image should be available for `linux/amd64` and (new) `linux/arm64` platforms now
    - the ludtwig executable is now the entrypoint of the image, so you don't need to call ludtwig and can immediately
      pass parameters
    - it's still an alpine based image to have compatibility with most CI pipeline environments

# v0.11.0

- Added new rule `twig-json-encode-escape-js` to avoid using `| raw` after `json_encode` and suggest using
  `| escape('js')` instead.
- [#143](https://github.com/MalteJanz/ludtwig/issues/143) Raised minimum required Rust version to 1.85 and upgraded used
  rust edition to 2024
- [#170](https://github.com/MalteJanz/ludtwig/pull/170) adjusted `html-attribute-name-kebab-case` rule to not trigger on
  twig components, as they often use camelCase parameters

# v0.10.0

- Bumped version of `ludtwig-parser` to `0.7.0`, which includes more parsing support (e.g. arrow functions, symfony
  twig components and Drupal's `trans` tags) as well as some bug fixes

# v0.9.0

- [#88](https://github.com/MalteJanz/ludtwig/issues/88) [BREAKING] Removed rule `unkown-token` because it is a debugging
  leftover and causes confusion. Please remove it from your config file.
- [#102](https://github.com/MalteJanz/ludtwig/issues/102) [BREAKING] Added `version` to `ludtwig-config.toml`, which
  should match the used ludtwig version. Ludtwig will display a warning if this doesn't match, to ensure the user keeps
  their config up to date and is aware of the latest feature additions (doesn't miss out on rules for example).
- [#50](https://github.com/MalteJanz/ludtwig/pull/50) Added rule `twig-block-duplicate`

# v0.8.3

- The used ludtwig version is now printed out every time ludtwig is executed
- [#90](https://github.com/MalteJanz/ludtwig/issues/90) Print out the used config file or environment variable overrides
- [#90](https://github.com/MalteJanz/ludtwig/issues/90) Added `--verbose` CLI flag to print out all used config values
  and maybe more details in the future
- [#103](https://github.com/MalteJanz/ludtwig/issues/103) Fixed bugs where the `twig-block-line-breaks` rule was not
  suggesting line breaks on top level in the file or suggested breaks when a comment was present before it

# v0.8.2

- Updated dependencies to latest versions

# v0.8.1

- Fixed an issue where `.ludtwig-ignore` in the current working directory (where ludtwig is executed) was not respected
  if not included in searching paths. Workaround was using `ludtwig .`.

# v0.8.0

- Added `twig-use-is-not-same-as` rule
- Added `twig-use-is-same-as` rule
- Added `twig-prefer-shopware-extends` rule
- Fixed `twig-block-name-snake-case` rule to handle digits correctly
- Fixed `twig-block-line-breaks` rule to not suggest line breaks inside HTML attribute strings

# v0.7.0

- Rewrite of almost the complete codebase to make ludtwig a full linter / formatter

# v0.6.1

- Hotfix for the parser:
  fixed a panic (attempt to subtract with overflow) for the parsing error line and column numbers reconstruction.
  this panic most likely only occurred on empty `.twig` files.

# v0.6.0

- [Feature #5](https://github.com/MalteJanz/ludtwig/issues/5):
  Implemented layered configuration via environment variables or `.toml` files.
  The default configuration file can be generated on the fly with the `-C` flag and
  contains documentation for each config key. There is also a `-c` option to specify the path
  to a configuration file that should be used / generated by ludtwig
  (that is only necessary if it isn't in the current working directory).
  The default values behave the same as before this update.
- [Removed #38](https://github.com/MalteJanz/ludtwig/issues/38):
  All async code has been removed which makes the code base easier to read and to maintain.
  Ludtwig will still utilize all the processor cores that are available with a thread pool.
  This change comes with a massive performance improvement (around 2x on my machine) and slightly
  decreases the size of the compiled release binary.
- [Feature #33](https://github.com/MalteJanz/ludtwig/issues/33):
  The first iteration of attribute reordering is implemented together with it's own configuration.
  The default ordering configuration is not final yet.
  Also, any tags which contain twig syntax skip reordering their attributes for now.
  This feature also discards part of the previously mentioned performance improvement.
  Documentation for this can be found in the default config.
  Feel free to play with this feature and provide feedback.
- [Parser Bugfix #2](https://github.com/MalteJanz/ludtwig-parser/issues/2):
  Line and column numbers for the human-readable errors should now be correct regardless of the line ending.
  They now also work correctly with utf-8 files.

# v0.5.1

- [Bugfix #29](https://github.com/MalteJanz/ludtwig/issues/29):
  Allow `.` or `./` (current working directory paths) as input.
- [Bugfix #30](https://github.com/MalteJanz/ludtwig/issues/30):
  Fix ludtwig formatted files line endings to use CRLF on windows and LF on linux and macOS.
- [Kown Issue](https://github.com/MalteJanz/ludtwig-parser/issues/2) :
  The parser does not report the correct line number on windows (CRLF line endings) for parsing errors.

# v0.5.0

- [Bugfix / Breaking change #27](https://github.com/MalteJanz/ludtwig/issues/27):
  Twig block nesting was causing missing empty lines around twig blocks in some cases.

# v0.4.0

- An Update of [ludtwig-parser (see changelog)](https://github.com/MalteJanz/ludtwig-parser/releases/tag/v0.3.0)
  and the use of iterators for the analyzing has improved the performance of ludtwig itself by around 20%.
- The analyzer for duplicate twig block names now also checks blocks that are inside html tag attributes.
- Code cleanup and refactoring

# v0.3.0

- Performance increase of around 91% (almost doubled) in some cases.
  This was made possible by switching the async runtime from tokio to async-std and doing
  some optimizations of the directory traversal (which was blocking code).
- \[BREAKING\] Improved directory traversal by skipping hidden directories and files

# v0.2.1

- Bump version for crates.io release.
- Extracted parser code into it's own repository and public crate.

# v0.2.0

- [FEATURE #4](https://github.com/MalteJanz/ludtwig/issues/4):
  Implemented twig syntax support for `if` / `elseif` / `else` / `for` / `apply` / `set` (without `=`) blocks.
  Also any other non hierarchical twig statement `{% ... %}` will now be parsed (but not validated)
- [FEATURE #16](https://github.com/MalteJanz/ludtwig/issues/16):
  Implemented support for twig comments and structures like `if` / `block` / ... in the attributes of an html tag.
  Tag attributes are only a subset of the AST structure and their children only can contain other Tag attributes (for
  example no html tag as an html attribute is possible).
- [FEATURE #19](https://github.com/MalteJanz/ludtwig/issues/19):
  Enabled parsing support for output expressions as html tag attribute names and allow any twig structure or output
  expression inside attribute values.
  This also allows nested quotes `"` that are inside twig syntax inside of a value like  
  `alt="{{ "something.other"|trans|striptags }}"`
- [REMOVED #21](https://github.com/MalteJanz/ludtwig/issues/21)
  Removed example analyzer that has checked that twig block names contain their parent block name.
  The reasoning behind this is that it looks not very useful in practice and clutters the output with warnings.
- [FEATURE]
  Added new analyzer that checks for duplicate twig block names.
- \[BUGFIX\]:
  Improved readability for parsing errors by displaying the error and its context in a way that is readable by the user.
  For example missing closing tags will give the context with each attribute to identify the right tag.
  The attributes were not displayed in a user readable way before this change.

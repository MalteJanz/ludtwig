# NEXT-VERSION

- [#209](https://github.com/MalteJanz/ludtwig/issues/209) Parse Twig 3.12 named arguments with `:` as well as `=`.


# v0.12.0

- [#212](https://github.com/MalteJanz/ludtwig/pull/212) Parse Twig `types` tags, including optional variables and mappings with or without braces
- [#216](https://github.com/MalteJanz/ludtwig/pull/216) Allow arbitrary HTML content in quoted attribute values


# v0.11.0

- [#187](https://github.com/MalteJanz/ludtwig/pull/187) Fix wrong parsing of `sw_end_embed` . Now only `end_sw_embed` is correctly parsed
- [#202](https://github.com/MalteJanz/ludtwig/pull/202) Parse HTML tags split across Twig branches, dynamic attribute names, XML declarations, unquoted boolean attribute
  values, and Shopware's `break` tag.

# v0.10.0

- [#179](https://github.com/MalteJanz/ludtwig/pull/179) Support parentheses-optional syntax for `same as` and
  `divisible by` twig tests (e.g. `is same as 0`)
- [#178](https://github.com/MalteJanz/ludtwig/pull/178) Add full twig whitespace token support (e.g. `{%-` or `{%~`)

# v0.9.0

- [#173](https://github.com/MalteJanz/ludtwig/pull/173) Add support for Shopware tokens `sw_use`, `sw_embed`, `sw_from`
  and `sw_import`.

# v0.8.0

- [#143](https://github.com/MalteJanz/ludtwig/issues/143) Raised minimum required Rust version to 1.85 and upgraded used
  rust edition to 2024
- [#168](https://github.com/MalteJanz/ludtwig/pull/168) Properly handle 'not in'
  and 'is not' as independent tokens and simplify parsing logic accordingly
- [#169](https://github.com/MalteJanz/ludtwig/pull/169) Fix parsing errors for twig prop declarations without default
  value like
  `{% props icon %}`
- [#170](https://github.com/MalteJanz/ludtwig/pull/170) Fix parsing errors for twig components that are namespaced, for
  example
  `<twig:my:namespaced:component />`
- [#171](https://github.com/MalteJanz/ludtwig/pull/171) Add support for twig spread `...` operator

# v0.7.0

- [#126](https://github.com/MalteJanz/ludtwig/pull/126) Added arrow function parsing
- [#126](https://github.com/MalteJanz/ludtwig/pull/126) [BREAKING] Changed parsing of `TWIG_ARGUMENTS` to include
  opening and closing parenthesis
- [#128](https://github.com/MalteJanz/ludtwig/pull/128) Fixed parsing of non self closing twig component HTML tags
- [#138](https://github.com/MalteJanz/ludtwig/pull/138) Added parsing support for `{% trans %}...{% endtrans %}` syntax,
  commonly found in Drupal projects
- [#141](https://github.com/MalteJanz/ludtwig/pull/141) Added remaining syntax support for symfony twig components

# v0.6.0

- [#50](https://github.com/MalteJanz/ludtwig/pull/50) Expose `Preorder` type for AST traversal
- [#109](https://github.com/MalteJanz/ludtwig/pull/109) Added parser documentation and some more AST utility method
  implementations
- [#116](https://github.com/MalteJanz/ludtwig/pull/116) Fixed parsing of raw text HTML elements like inline script and
  style tags

# v0.5.3

- [#96](https://github.com/MalteJanz/ludtwig/issues/96) Fix parsing of twig component tags
- [#89](https://github.com/MalteJanz/ludtwig/issues/89) Allow parsing of less than sign in text

# v0.5.2

- Updated dependencies to latest versions

# v0.5.1

- [#79](https://github.com/MalteJanz/ludtwig/issues/79) Fix two failing tests when running `cargo test --release`
- [#82](https://github.com/MalteJanz/ludtwig/issues/82) Fix parsing of unquoted twig hash syntax, when it only consists
  of a single underscore

# v0.5.0

- Fix HTML Tag name parser token collisions, which caused tags like `source` to not parse correctly
- Fix Twig accessor parser to allow array indexing by dot operator
- Fix lexer and parsing of colon word syntax like `:special-attribute` as HTML attribute and now support `array[:upper]`
  as Twig slice

# v0.4.0

- Rewrite of the whole parser to make it lossless and implemented error recovery

# v0.3.3

- Hotfix: fixed another panic (attempt to subtract with overflow) for the parsing error line and column numbers
  reconstruction.

# v0.3.2

- Hotfix: fixed a panic (array index out of bounds) for the parsing error line and column numbers reconstruction.

# v0.3.1

- [Bugfix #2](https://github.com/MalteJanz/ludtwig-parser/issues/2):
  Line and column numbers for the human-readable errors should now be correct regardless of the line ending.
  They now also work correctly with utf-8 files.

# v0.3.0

- Mostly fixed a performance regression:
  Average template parsing performance is increased by ~295% since last version \[266us -> 87us\].
  It is still ~10% \[from 78us\] behind the performance before the advanced html tag attribute parsing was implemented
  (but this is expected).
- Added iterator implementations for the AST structures.
  There is one basic iterator which visits all nodes in the AST and a advanced iterator which visits all nodes together
  with a context.
  This context contains information about it's neighbor nodes and so on.
- Removed `HasChildren` Trait because it was not as useful as it seems and was not implemented for all AST types.

# v0.2.1

Initial release as a separate crate from ludtwig.

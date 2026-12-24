# Robust parsers, Phase 6: data formats (plan)

Requirements: `RobustParsers-requirements.md` §7.4 (XML), §7.5 (JSON), §7.6 (TOML), §7.9 (ROS 2 interface files), §8
(integration, step 6 for `parseMSD`), §10 (criteria), §11 (Phase 6: criteria 1–3, 6, 7, and 9 for each; criterion 5
for the MSD adapter). Inventory: `RobustParsers-phase0-languages-inventory.md`, sections *XML*, *JSON*, *TOML*, *ROS 2
interface files*, with their corrections.

## Starting point

- **Four structural parsers, one consumer.** Of the four formats only XML has a reader today: `MSDParser` (JDK SAX)
  reads `microkit.system` for the Microkit system report (`MicrokitReporterPlugin`, through `Parsers.parseMSD`). JSON,
  TOML, and `.msg` have no consumer; they are delivered as indexes with tests (§8 step 7).
- **The MSD consumer.** For each non-synthetic thread the reporter:
  - looks up the protection domain `<thread>_MON` and takes its first child protection domain
    (`getProtectionDomain(…).get.protection_domains(0)`);
  - finds the one `map` whose `setvar_vaddr` starts with `<port>_queue_<n>`, and halts if there is none or several;
  - links that map's position in the report (JSON and README, by line).

  `MSDParser` itself throws on any root or `virtual_machine` child it does not know, asserts a channel has two
  children, and takes `.get` of a missing `program_image`. Its positions are line and column only (offset and length
  0): a start tag begins at its `<` (found through a reader that remembers, per line, the last `<` before a `>`) and
  ends where SAX reports the end tag's end. It reads `xi:include`'s `href` but not the schedule file.
- **Corpus** (test resources, without `target/`, `build/`, `install/`, `log/`, `out/`, `CMakeFiles/`,
  `slang-build/`, `.git/`, `.idea/`):

  | Format | Files |
  |---|---|
  | XML | 440 `.xml` (238 `package.xml`, 165 `.launch.xml`, 37 `microkit.schedule.xml`), 39 `microkit.system`; 81 `.system` in all, of which many are OSATE properties files, not XML (classify by content) |
  | JSON | 453 `.json`: 164 AIR instance models (inputs, up to 14 MB), codegen and attestation reports, `TRUSTED_ASSUMPTIONS.json`, and `expected/` test bundles that embed whole generated files as strings |
  | JSON with `#` comments | 19 `colcon.meta` (micro-ROS) |
  | TOML | 290 `.toml`: `Cargo.toml` (110 user-editable, 27 do-not-edit, 11 hand-written) and `rust-toolchain.toml` |
  | ROS 2 interfaces | 467 `.msg`; no `.srv` or `.action` |

  Codegen output from the test suites (`jvm/src/test/results/`) is added to the corpus as in Phase 4. The inventory
  records what codegen emits and what it never does (DOCTYPE, CDATA, entities in XML; JSONC; most of TOML beyond simple
  tables; `.msg` defaults, bounds, and `pkg/Type`): those constructs stay in scope, covered by fixtures.
- **Markers.** XML: `<!-- BEGIN MSD CONTENT MARKER -->`, `<!-- BEGIN CONTENT MARKER <pd> -->`, and ROS 2's pairs of
  identical comment lines (no BEGIN/END keyword: paired by order). TOML: `# BEGIN/END MARKER …` and
  `# PLACEHOLDER MARKER …`. `colcon.meta`: `#` comments. JSON: none, but a top-level `"_comment"` member is the edit
  policy. Edit-policy headers in every commented format. Marker polarity (`invertMarkers`) differs: the XML regions are
  user content, the Cargo R2U2 block codegen's.
- **Shared infrastructure** from Phases 1–5: `SourceText`, `Span`, `Region`, `ParserLimits`, `CommentMeta`
  (markers, placeholders, edit-policy headers), and the recovery, round-trip, and corpus harnesses (`ParserCorpus`).
- **Oracles available here:** the JDK's StAX (`javax.xml.stream`, with event locations), `xmllint`, Jackson
  (`jackson-core`, in the library cache, with token locations), and Python 3.12's `tomllib` and `json` (structure, no
  locations). No rosidl (ROS 2 is not installed).

## Compatibility matrix (XML, `MSDParser.parse` → `MSDContainers.system`)

| # | Value | Today | Projection |
|---|---|---|---|
| M1 | `system` with its protection domains (nested), memory regions, channels, and the `xi:include` as `domain_schedule(href)` | read by element name; any other root or `virtual_machine` child throws; a missing attribute throws; the schedule file is checked to exist but not read | Equal for files the old reader handles; an unknown element is listed and skipped, a missing attribute a warning and no value (guarded, no exception) |
| M2 | each element's `pos` | line and 1-based column of its `<`, end at the end tag's end as SAX reports it; offset and length 0; uri relative to the report dir | DF1 (b): the element's real span, start tag's `<` through the end tag's `>`, with offset and length; begin lines compared with the old reader's, each difference listed by cause |
| M3 | `protection_domain.kind` | from the name (`pacer`, `_MON`) | Equal |
| M4 | attribute values | as SAX decodes them (entities resolved) | The index's logical values: equal |
| M5 | order | document order | Equal |

The consumer's own `.get`s, `protection_domains(0)`, and the map `halt` become guarded lookups (`ReportLookup`), as
for the other consumers: a missing or ambiguous artifact is a warning and no link.

## Decisions for the owner

- **DF1 (MSD positions, M2).** (a) The projection gives the old values: line and column of the `<`, the end as today,
  offset and length 0. Reports stay as they are. (b) Real spans: begin at the `<`, end at the end tag's `>`, with
  offset and length. Links use only the begin line, so reports would change only where the old begin differs (a
  comment on the same line before the tag). Recommendation: (a) for the lines and columns, which the parity test
  then checks exactly; whether to also fill offset and length (no consumer reads them) can wait for Phase 9.
- **DF2 (oracles for criterion 2).** (a) Per format, an independent reader of the same files:
  - XML: StAX, comparing the element tree, attributes (logical values), text, comments, and PIs with their locations;
    `xmllint --noout` for well-formedness;
  - JSON: Jackson, comparing every value's kind and token location, members and keys (strict mode), and duplicate keys;
  - TOML: `tomllib`, comparing every key path and value (structure only; positions by fixtures);
  - `.msg`: no independent reader here; the format is a line grammar, checked by fixtures against rosidl's grammar as
    documented.

  (b) Fixtures only. Recommendation: (a), with the tools kept in the review archive as for Phases 4 and 5.
- **DF3 (selector).** As DA4: `org.sireum.hamr.codegen.parsers.msd` (or `HAMR_MSD_PARSER`), values `legacy`
  (default) and `robust`; the robust path adds a report note.
- **DF4 (scope of the optional constructs).** The inventory marks as never emitted: JSONC, `.srv`/`.action`, TOML's
  rarer forms, and Cargo's rarer dependency tables. (a) Implement them all as §7 lists them (they are small, and user
  edits may add the TOML and Cargo ones). (b) Leave JSONC and `.srv`/`.action` out. Recommendation: (a).
- **DF5 (large JSON).** AIR instance models reach 14 MB; §7.5 requires linear time and recorded timings. (a) In the
  corpus and the speed table, with a separate target (one second per 10 MB). (b) Only the generated JSON.
  Recommendation: (a).

**Decided (owner, 2026-12-23):**
- **General-purpose XML.** The XML parser and its index are schema-agnostic: nothing in them knows Microkit,
  package.xml, or launch files; what is Microkit-specific lives only in the MSD projection. When a schema is provided
  (for example the XSD a `package.xml` names in its `<?xml-model?>` PI), it is incorporated as a separate layer over the
  index (checks and diagnostics, never a parse failure); the index is designed so such a layer can be added. Schema
  support waits (owner, 2026-12-23): not in this phase.
- **Device trees and schema support, later (owner, 2026-12-23, on Codex p6b #6).** "We will eventually want to parse
  dtd models, e.g. in order to determine the memory layout for a board. So we eventually want dtd and schema support."
  The owner then made clear that "dtd models" means device trees (`.dts`, which describe a board's memory layout),
  a format of its own and not XML. So the later work is a device-tree parser alongside XML schema support. Neither
  is in this phase, and the XML parser still reads no DTD. The owner added (2026-12-23): "we will want to support
  device tree parsing and, if possible, resolution". Resolution means producing the resolved tree a board's memory
  layout is read from:
  - `/include/` and C-preprocessor includes;
  - overlays and `&label { … }` extensions;
  - `/delete-node/` and `/delete-property/`;
  - labels and phandle references;
  - `#address-cells` and `#size-cells` for `reg` and `ranges`.

  That work is a separate deliverable after this phase. an entity reference other than the five predefined ones is kept as written
  (an error without a DOCTYPE), and a DTD's attribute defaults and types are not applied. The MSD projection warns
  where an attribute it uses holds such a reference (where SAX, the old reader, would expand it).
- DF1 (b): the MSD projection gives real spans, from the `<` of the start tag through the `>` of its end tag (or of an
  empty-element tag), with offset and length. Report links may move where the old begin differed; the changed expected
  outputs go to the owner for review before they are accepted.
- DF2 (a): independent readers as oracles (StAX and `xmllint`, Jackson, `tomllib`; fixtures for `.msg`), kept in the
  review archive.
- DF3: the selector `org.sireum.hamr.codegen.parsers.msd` / `HAMR_MSD_PARSER`, default `legacy`.
- DF4 (a): every construct §7 lists, the optional ones included.
- DF5 (a): the AIR instance models in the JSON corpus and the speed table, with their own target.

## Steps

0. **Inventory refresh:** recount the four corpora with `results/`, classify `.system` and other files by content,
   pin the versions (XML 1.0 fifth edition and Namespaces 1.0, RFC 8259, TOML 1.0.0, the rosidl `.msg` format of Humble
   and Jazzy).
1. **XML** (shared, `parsers/xml`): lexer and parser (declaration, comments, PIs, CDATA, DOCTYPE with an opaque
   internal subset, elements, attributes in both quotes, character and predefined entity references with logical
   values); namespace prefixes resolved against in-scope `xmlns`; recovery (mismatched end tags, unclosed elements at
   EOF, bare `<` and `&`, unquoted attribute values); the index (element tree with name, start-tag, end-tag, and
   content spans; attributes; text), markers through `CommentMeta`, and the lookups of §7.4 (`elements`, `children`,
   `attribute`, the path query, `markerRegion`).
2. **JSON** (`parsers/json`): strict RFC 8259, hash-comment mode (`colcon.meta`), JSONC mode; recovery (comments and
   trailing commas in strict mode, unescaped quotes from string templates, missing commas and closers); the index
   (every value with its span, members with key and value spans, duplicates as candidates, `"_comment"`); JSON Pointer
   and `members`. Linear time on 14 MB.
3. **TOML** (`parsers/toml`): TOML 1.0.0 in full; redefinitions and other semantic errors diagnosed, entries kept; the
   index (every key path with key, value, and header spans); `value`, `table`, and the Cargo dependency helpers; TOML
   markers and placeholders.
4. **ROS 2 interfaces** (`parsers/rosmsg`): `.msg`, and `.srv`/`.action` sections; fields and constants (spaces around
   `=`), arrays and bounds, qualified types, comments as documentation; `fields`, `field`, `constants`.
5. **Position spot checks (criterion 7)** for the four, one fixture per indexed kind, and the inventory's hazards
   (markup in comments, identical ROS marker lines, multi-line start tags, `"_comment"`, irregular TOML spacing,
   `.msg` without a final newline). Codex review of steps 0–5.
6. **Recovery and limits (criteria 1, 3, 6, 9):** a seeded fuzz of each format, damage inside and outside the
   envelope, token grids, round trip with Unicode and NUL and CRLF, nesting limits, scaling (AIR included).
7. **Corpus and oracles (criterion 2; DF2):** every file of each format with zero errors (known defects listed), the
   regions counted; the oracle comparisons and their self-tests.
8. **MSD integration (criterion 5; DF1, DF3):** `MsdLegacyProjection` by the matrix, the selector and robust path,
   guarded lookups in the consumer, a parity test against `MSDParser` on the corpus and on differential fixtures
   (with negative mutations), MicrokitTests with both readers. Codex review of steps 6–8.
9. **Documentation of the limitations, the recorded run, and closing** as in Phases 4 and 5.

Exit criterion (§11): criteria 1–3, 6, 7, and 9 for each of XML, JSON, TOML, and ROS 2 interface files; criterion 5
for the MSD adapter.

## Progress

- **Step 0 (2026-12-23).** Corpus at the current revisions, by content (test resources; `results/` from the test
  suites' runs in this tree):

  | Format | Resources | `results/` |
  |---|---|---|
  | XML (a `<` first) | 483 files, 0.8 MB | 1,130 files, 1.8 MB |
  | JSON: AIR instance models | 170 files, 125 MB (largest 14 MB) | 33 files |
  | JSON: `expected/` test bundles | 159 files, 54 MB | — |
  | JSON: other (reports, attestation, …) | 124 files, 18 MB | 191 files, 3.4 MB |
  | `colcon.meta` | 19 | 50 |
  | TOML | 290 | 746 |
  | `.msg` | 467 | 942 |

  The 38 files named exactly `.system` are OSATE project files (`projects=.`), not XML; every other `.system` file is
  XML. No `.srv` or `.action`. Versions pinned: XML 1.0 (fifth edition) with Namespaces in XML 1.0; RFC 8259; TOML
  1.0.0; the rosidl `.msg` format of Humble and Jazzy.
- **Step 1, first pass (2026-12-23, uncommitted).** `parsers/xml` (shared): `XmlLexer`, `XmlSyntax`, `XmlIndex`.
  - **Lexer:** two modes (content, tag) and lossless tokens; whitespace in tags is trivia.
  - **Parser:** the tree of elements, attributes, text, CDATA, comments, PIs, the declaration, and an opaque DOCTYPE;
    logical values (predefined and character references, line-end and attribute whitespace normalization; other
    entities kept as written); namespace prefixes resolved in scope; the recovery envelope of §7.4.
  - **Index:** each element's name, start-tag, end-tag, content, and whole spans (from `<` to `>`); attributes with
    name, value, and raw spans and logical values; `children`, `childElements`, `elements`, `elementsNs`,
    `attribute`, `attributeValue`, `textOf`, `elementAt`, the path query, and `markerRegion`.
  - **Markers:** `CommentMeta.scanWith` takes the comment opener's length (4 for `<!--`; `scan` keeps 2), so XML's
    keyword markers, ROS 2's positional ones, and the edit-policy headers are found.

  Schema-agnostic throughout. `XmlParserUnitTest` (5): a Microkit system description (namespaces, a multi-line start
  tag, the path query, a marker region, the edit policy, markup inside a comment); a `package.xml` with its PI and
  positional markers, also with CRLF; references, CDATA, DOCTYPE, single quotes; eleven recovery cases; and a corpus
  sweep: 1,613 XML files in `resources/` and `results/`, no error, every one lossless, under a second. Type check
  clean.
- **Step 2, first pass (2026-12-23, uncommitted).** `parsers/json` (shared): `JsonLexer`, `JsonSyntax`, `JsonIndex`.
  - **Modes:** `Strict` (comments and trailing commas reported), `HashComment` (`colcon.meta`), `Jsonc`.
  - **Parser:** an explicit stack (no recursion: 100,000 levels parse), every value with its span, members with their
    keys' spans, and duplicates kept. A top-level `"_comment"` member is the edit-policy header; `#` comments' markers
    go through `CommentMeta.scanWith` (opener 1).
  - **Recovery:** a missing `,` or `:`, a trailing comma, a non-string key, mismatched or stray closers, missing
    values, unclosed containers, a string unterminated at its line's end, and an unescaped quote inside a string (a
    quote followed by what cannot follow a string, as codegen's unescaping templates can make).
  - **Index:** strings decoded on demand (escapes, surrogate pairs); `children`, `members`, `member`, `string`,
    `key`, and the JSON Pointer.

  `JsonParserUnitTest` (4): values, spans, keys, duplicates, pointers with `~0`/`~1`, escapes, `"_comment"`; the three
  modes with markers; thirteen recovery cases and deep nesting. The corpus sweep covers `resources/` and `results/`:
  683 files (201 MB, AIR and test bundles included), 2.8 million values, no error, every one lossless. The largest
  (14 MB AIR) parses in 0.9 s.
- **Step 3, first pass (2026-12-23, uncommitted).** `parsers/toml` (shared): `TomlSyntax`, `TomlIndex`.
  - **Scanner:** driven by the parser, since a token depends on whether a key or a value is expected, and lossless
    (spaces, tabs, and `#` comments are trivia; newlines are tokens).
  - **Language:** TOML 1.0.0 in full: tables, arrays of tables, bare, quoted, and dotted keys, inline tables,
    multi-line arrays, the four string forms (decoded on demand), integers in every base, floats with `inf`/`nan`,
    the four date-time forms.
  - **Semantic errors** reported, entries kept: duplicate keys and tables, keys below values, extended inline tables,
    dotted keys against header tables, array-of-tables conflicts.
  - **Recovery** per line: an unclosed array ends where a line starts an entry; an unclosed inline table at its line's
    end; nesting bounded by `maxNesting`.
  - **Index:** every key path (array-of-tables elements as `[n]`) with key, segment, and value spans and its header;
    `value`, `table`, `headersOf`, and `cargoDependencies` (every §7.6 table, the three written forms, the
    version/path/git/features spans); `#` markers, placeholders, and the edit policy.

  `TomlParserUnitTest` (4):
  - a Cargo manifest with inline tables, a sub-table, dotted keys, a multi-line array, the R2U2 marker, and the edit
    policy;
  - TOML 1.0 forms codegen never writes;
  - fifteen semantic-error and recovery cases;
  - the corpus sweep: 1,036 TOML files, 5,077 Cargo dependencies, no error, every one lossless, in 0.5 s.
- **Step 4, first pass (2026-12-23, uncommitted).** `parsers/rosmsg` (shared): `RosInterface`, line by line as
  rosidl reads the format.
  - **Language:** `#` comments (outside quoted defaults); `---` separators (none in a message, one in a service, two
    in an action); fields with defaults; constants (spaces allowed around `=`); types with `pkg/`, string bounds, and
    array suffixes; documentation (the comment lines above an entry and its trailing comment).
  - **Checks:** rosidl's name rules, primitive non-array constants, and well-formed types and bounds, reported with the
    entry kept; lossless; the edit-policy header.

  `RosInterfaceUnitTest` (4): codegen's forms (the header, enum constants with and without spaces, a fixed array, no
  final newline); defaults, bounds, qualified types, and documentation, in a service and with CRLF, and an action's
  three sections; eleven error cases, empty and comment-only files; the corpus sweep: 1,409 interface files, 2,436
  fields and constants, no error, every one lossless. Type check clean.
- **Step 5 (2026-12-23, uncommitted).** Criterion 7: one test per parser pins the spans of every indexed kind after a
  character outside the BMP (code-point offsets, 1-based columns).
  - **XML:** declaration, DOCTYPE, a multi-line comment and its body, an element's name, start-tag, end-tag, content,
    and whole spans, attributes in both quotes (name, value, raw), a default and a prefixed namespace, text with a
    reference and its logical value, CDATA, a PI; a comment after an element on its line is no marker.
  - **JSON:** a non-BMP key, every value kind, keys' spans, an array element (no key).
  - **TOML:** a header with spaces and a quoted segment, a dotted key with a quoted segment and its segment spans, a
    multi-line string, a multi-line array and its elements, an inline table and its member, an array-of-tables
    header.
  - **ROS 2:** a qualified, bounded array type with a default and a trailing comment, a constant with spaces.

  With the earlier fixtures (the inventory's hazards among them): `XmlParserUnitTest` 6, `JsonParserUnitTest` 5,
  `TomlParserUnitTest` 5, `RosInterfaceUnitTest` 5, all passing.


## Codex review of steps 0–5 (p6a)

Codex reviewed steps 0–5 on 2026-12-23: 3 P1 and 18 P2 (brief and review in the archive, `codex-p6a-*`). It found no
crash, no loop that fails to advance, and no gap or overlap in the token tiling. All 21 are fixed (2026-12-23,
uncommitted).

- **P1:**
  1. **TOML Cargo sub-tables.** `[dependencies.foo]` gave the whole header key as the dependency's name span.
     `TomlHeader` now keeps its key's `segmentSpans`, and the name span is the dependency's segment; the test that
     expected the wrong span is corrected.
  2. **JSON's unescaped-quote heuristic.** It merged `"x""b"` when a comma was missing. A quote followed by a quote
     now ends the string, so the missing-comma recovery keeps both members.
  3. **TOML array recovery.** An unclosed array now also ends at a quoted key before `=`. A bracketed line inside an
     array is a header only when it is alone on its line and what it brackets is no value and not only quoted
     segments, so `[1]`, `[1.5]`, `[true]`, and `["s"]` stay elements of a valid array.
- **XML (P2):**
  - comments and PIs in a DOCTYPE's internal subset are skipped by their own delimiters;
  - CDATA, comment, and PI values normalize line ends;
  - a character reference of any length decodes, its value saturating past U+10FFFF;
  - the XML declaration's `version`, `encoding`, and `standalone` are checked (presence, order, values);
  - a PI target must be a name, not `xml` in any case, and without `:`;
  - XML's NameStartChar and NameChar ranges are used;
  - literal characters XML does not allow are reported;
  - a bare `&` in an attribute value is reported;
  - namespace constraints are enforced: reserved `xml` and `xmlns` bindings, `xmlns:p=""`, QName structure, an
    element with the `xmlns` prefix, and two attributes with one expanded name.
- **TOML (P2):**
  - strings are checked for invalid escapes, Unicode escapes that name no scalar value, and literal control
    characters, in keys too;
  - dates and times are range-checked (month, day by month and leap year, hour, minute, second up to 60 as TOML
    1.0.0's grammar allows, offset);
  - an inline table inside an array is defined under its element's path, so each instance is checked, and a dotted
    key inside an inline table goes through `walk` (`a={x=1,x.y=2}` is reported).
- **JSON Pointer (P2).** Array indices follow RFC 6901 (`0` or no leading zero; `-` selects nothing), and a `~` not
  followed by `0` or `1` makes the pointer select nothing.
- **Markers, in the shared `CommentMeta` and `SourceText` (P2):**
  - a marker comment must also have nothing but spaces and tabs after it on its line;
  - a marker or placeholder must be on one line, while a policy header may span lines;
  - a byte-order mark at the start of the input is not part of the first line;
  - positional markers pair by body, each distinct line pending on its own, so different ones nest.

  For line comments (Rust, C, AADL) nothing changes: they end at their line's end.
- **ROS 2 (P2).** These follow rosidl's jazzy `parser.py`, which a fetch of its source confirmed:
  - a line splits at its first `#`, inside a quoted string too, and the fixture that expected otherwise now expects
    rosidl's split;
  - an empty string constant is valid, with a zero-length value span;
  - an unescaped inner quote in a quoted string constant is reported;
  - fixed and bounded arrays need a positive size;
  - package names, type names (with rosidl's `Sample_` and `_Request`/`_Response`/`_Goal`/`_Result`/`_Feedback`
    allowance), and constant names (no double or trailing underscore) follow rosidl's patterns;
  - a service without its `---`, an action without two, and a separator line that is not exactly `---` are
    reported.
- **Lookups (P2).** `children` (JSON, XML), the other XML and ROS lookups, and JSON Pointer steps build their results
  in buffers. `cargoDependencies` makes one pass over the keys and one over the headers, keeping each dependency's
  parts by path.
- **Tests (P2).** The TOML `winapi.version` assertion now checks the decoded value, with the other spelling of the
  path tested separately.

New fixtures cover every finding: XML 1 test (some 40 cases), JSON 2 groups, TOML 1 test (some 25 cases), and ROS 2
some 15 cases. The type check is clean.

Results, on the `p6-core` core compiled for the `hamr-codegen` slice:
- Phase 6 unit tests: `XmlParserUnitTest` 7, `JsonParserUnitTest` 5, `TomlParserUnitTest` 6, `RosInterfaceUnitTest` 5,
  all passing.
- Corpus sweeps, no errors in any:
  - XML: 1,713 files;
  - JSON: 683 files;
  - TOML: 1,036 files and 5,077 Cargo dependencies;
  - ROS 2: 1,547 interface files, each `.srv` and `.action` parsed as its kind.
- Classes rerun for the shared marker change, all passing: `RustParserUnitTest` 94, `RustReporterParityTest` 3,
  `RustParserRecoveryTest` 3, `CParserUnitTest` 49, `CReporterParityTest` 4, `CParserRecoveryTest` 6,
  `AadlParserUnitTest` 9, `AadlReporterParityTest` 6, `AadlParserRecoveryTest` 8.

Not reviewed: these fixes.

## Step 6: recovery and limits (2026-12-23, uncommitted)

The new test class `DataParserRecoveryTest` has 6 tests, all passing. It treats the four formats alike, through a
small adapter per format. Each adapter gives the format's items, tokens, lossless check, index-link check, and
envelope rules.

**Items.**
- **XML:** each element's start tag (name, attributes with values and spans) and extent (span, end tag,
  uncertainty); each comment, PI, CDATA section, declaration, and DOCTYPE. Text runs are not items, because a damaged
  tag's text joins them.
- **JSON:** each value: its kind, key and key span, and span, with a container's opener and extent as separate items.
- **TOML:** each key/value pair, array element, container extent, and header.
- **ROS 2:** each entry.

An item is kept when it appears again with the same description, its positions shifted by the edit, and not newly
uncertain. Its attribution must also be unchanged, unless the envelope excuses it: a TOML key's table, an entry's
section.

**The tests:**
- **Criterion 1, fuzz.** A seeded fuzz runs 1,008 mutations for each of XML, strict JSON, JSONC, TOML, and ROS 2.
  - The seeds are the fixture and 20 small corpus files of that format.
  - The mutations are truncations, deletions of 1–8 code points, and insertions of delimiters, keywords, NUL, a BOM,
    CR, and non-BMP characters.
  - Result: no crash, every result lossless, and every index link and span in range.
- **Criterion 3, grids.** Each token of a fixture with every construct is deleted, or replaced by `!`: 202 XML edits,
  104 JSON, 36 JSONC, 224 TOML, and 64 ROS 2.
  - Every item that does not hold the edited token is kept.
  - Excused by the envelopes:
    - a container's members, when its opener is lost (JSON, TOML);
    - in TOML, what starts on the damaged line, with the containers it opens there; and what starts on the next
      line when a newline is lost;
    - in ROS 2, the entries on both sides of a lost newline;
    - the table or section of what follows a damaged header or separator, or one joined to the line next to it.
- **Criterion 3, inside the envelope.** Damage is inserted inside one item, and every other item is kept.
  - **XML:** an end tag that matches nothing, a bare `<` and `&`, an unclosed element, 300-deep nesting with one
    closer missing, a duplicate attribute, a forbidden character reference, and damage in a start tag.
  - **JSON:**
    - stray characters;
    - an extra `]`, an extra `,`, a missing key, and a missing `:` or `,`;
    - 100 unclosed `[` before a member, and 300-deep valid nesting;
    - a member where a value belongs.
  - **TOML:** stray characters, an unclosed inline table or array, 300-deep `[` (reported as too deep), a bad date, an
    invalid escape, and a non-value inside an array.
  - **ROS 2:** a bad name, type, or bound.
  - **Equal-length edits** in each format.
- **Criterion 3, outside the envelope.** An unterminated XML comment, CDATA section, attribute value, or PI; a JSON
  block comment in either mode; a TOML multi-line string in either quote. Later closers are removed, so nothing can
  close the damage.
  - The parser ends, stays lossless, and reports the damage.
  - The items wholly before it are intact, none after it survives, and the containers holding it are uncertain.
  - ROS 2 has nothing that spans lines: an unterminated quote affects only its own line.
- **Criterion 6, round trip.** 210 variants of the fixtures (a BOM, NUL, a non-BMP character, a combining sequence,
  CRLF, a bare CR, tabs, at the start, at the end, mid-file, and inside strings) and all 1,629 corpus files under 2 MB.
  The concatenated token and trivia slices reproduce the input, and their UTF-8 bytes too.
- **Nesting limits and criterion 9.** Eighteen scaling cases, timed at 2,000 and at 16,000 elements:
  - XML siblings, depth, unclosed, mismatched end tags, attributes, and `children`/`path`;
  - JSON arrays, depth, unclosed, mismatched closers, and `children`/`pointer`;
  - TOML keys, tables, arrays of tables, a long array, unclosed arrays, and `cargoDependencies`;
  - ROS 2 fields with `fields` and `constants`.

  All ratios are between 5.1 and 12.3, where linear is 8. The test fails at 24, which is three times linear: quadratic
  would show 64, and the margin allows for a loaded machine. During this run the load average was about 30, from
  another session's JVMs.
  - 200,000-deep XML and JSON parse whole, without recursion; TOML reports its nesting limit.
  - The largest AIR file (14.1 M characters) parses in 813 ms.

**What the tests found, fixed (uncommitted):**
- **JSON:**
  - The unescaped-quote heuristic continued a string after any character that cannot follow one, such as `"x"!`.
    It now continues only before a letter, a digit, `_`, or a non-ASCII character, as in codegen's `"say "hi" now"`.
  - A missing key (`:`, `{`, or `[` where a key belongs) now reads the member without one.
  - A member (`"key":`) inside an array closes the arrays up to its object (the array was missing its `]`).
  - A member where a value belongs, or at the top level, opens an object missing its `{`, reported and uncertain.
  - Before these, a lost key, `]`, or `{` pushed every later member into the wrong container.
- **TOML:**
  - Inside an array, text that cannot start a value is now reported and skipped to the next `,`, `]`, `}`, comment,
    or line end. It used to end the array.
  - Every array open at a line start that begins a new entry now ends there, however deep. Before, only the innermost
    one did, so 300 unclosed `[` swallowed the next key.
- **Quadratic work.**
  - The runtime's `HashSMap` and `HashSSet` copy their storage on every update. That made TOML's definitions and
    array-of-tables counts, the p6a rewrite of `cargoDependencies` (p6a said linear; it was not), and XML's duplicate
    attribute checks quadratic.
  - The new shared `StrTable` (Slang: a mutable string-keyed hash table, open addressing over `MSZ`) replaces them.
  - `ISZ :+` accumulations became buffers: XML start-tag attributes, TOML and JSON comment lists, JSON roots,
    ROS 2 sections, and the TOML lookups.

The unit tests still pass after these fixes: `XmlParserUnitTest` 7, `JsonParserUnitTest` 5, `TomlParserUnitTest` 6,
`RosInterfaceUnitTest` 5, each corpus sweep with no errors. The type check is clean. Not reviewed: step 6 and these
fixes.

## Step 7: corpus and oracles (2026-12-23, uncommitted)

**Criterion 2.** The new `DataParserCorpusTest` is the recorded corpus run: 1 test, passing.
- **Corpora,** per format:
  - `resources`: the test resources, INSPECTA-models included; the expected-result bundles are themselves JSON
    files here;
  - `results`: what the test suites generated;
  - `bundles`: the generated files inside the expected-result bundles, which are not on disk and which the unit-test
    sweeps never read.
- **Formats:** XML by content (a `.system` file is XML only when it starts with `<`); JSON by mode (strict, JSONC
  under `.vscode/`, hash comments for `colcon.meta`); ROS 2 interfaces by kind.
- **Manifest:** each corpus prints one, with files, bytes, tokens, the tokens parsed and those in opaque, recovered,
  and uncertain regions, and the items by kind.
- **Result:** 5,406 files in 10.6 s.
  - Every file parses without an error and losslessly, so `knownDefects` is empty.
  - No file has a recovered or uncertain region, and no XML file has an internal DTD subset (the one opaque
    construct).

| Format | Corpus | Files | Tokens | Items |
|---|---|---|---|---|
| XML | resources / results / bundles | 483 / 1,230 / 86 | 80,155 / 178,852 / 36,260 | 27,045 elements, 29,701 attributes, 3,908 markers |
| JSON | resources / results / bundles | 472 / 211 / 3 | 10,348,370 / 232,857 / 120 | 2.8 M values, 69 hash-comment files, 81 policy headers |
| TOML | resources / results / bundles | 290 / 746 / 338 | 26,756 / 68,866 / 31,357 | 19,615 keys, 6,738 Cargo dependencies |
| ROS 2 | resources / results | 467 / 1,080 | 4,250 / 8,711 | 1,561 fields, 1,110 constants |

**DF2 (a), the oracles.** The tools, outside the repository, are `phase6-tools/` in the review archive:
`run-oracle6.sh`, `oracle/Oracle6.scala`, `Fixtures6.scala`, `xml6.py`, `toml6.py`, and a README. The run is recorded in
`oracle/recorded-run-2026-12-23/`.
- **XML:** the event stream against StAX, each start tag's end position included (line and UTF-16 column), and the
  verdict against xmllint.
- **JSON:** the token stream against Jackson's streaming parser, each token's UTF-16 offset included.
- **TOML:** the whole typed document tree against Python's `tomllib`.
- **ROS 2:** 38 fixtures that encode rosidl's jazzy `parser.py`.
- **Agreement fixtures:** 89 for XML, JSON, and TOML. Good ones must be accepted by both sides with equal results,
  bad ones rejected by both. The `-lenient` ones are those StAX or Jackson are known to accept; there the robust
  verdict is held to xmllint's, or stands alone for JSON.
- **Self-tests:** each comparator has one. Each kind of wrong record (a dropped, renamed, swapped, or changed event, a
  shifted position, a flipped verdict, a changed value, kind, or key) must fail. All 924 mutations were caught.

**Result:** no difference on any corpus file or fixture.
- XML: 121,595 events;
- JSON: 6.16 M tokens;
- TOML: 19,615 keys;
- xmllint: verdicts agree on all 1,799 XML files and 38 fixtures;
- rosidl: all 38 fixtures agree.

The first run's fixture failures were all oracle conventions, now handled in the adapters:
- StAX and Jackson skip a leading BOM only on byte input; the adapters strip it and shift the positions back.
- Jackson's streaming parser accepts an empty input, so that fixture is marked lenient.
- xmllint exits 0 after a namespace error, so any `error :` line now counts as a rejection.

Not reviewed: step 7 and its tools.

## Step 8: MSD integration (2026-12-23, uncommitted)

**The projection.** `MsdLegacyProjection` (Slang, in the reporter's package) projects the general-purpose XML index
onto `MSDContainers.system`, as matrix rows M1–M5 say. It is the only Microkit-specific reading of the index.
- **M1:** elements and attributes are matched by name as written, as the old reader matches SAX's qualified names.
  Where the old reader throws, the projection warns and goes on:
  - an unknown element is skipped;
  - a missing attribute is an empty value;
  - a channel without exactly two `end` children is skipped;
  - a missing `program_image`, `vcpu`, or `xi:include` is an empty one at its parent's position;
  - a missing schedule file is a warning; the old reader errors on it, and the report was suspended.

  A root other than `system`, or none, gives a warning and no system.
- **M2 (DF1 (b)):** each position is the element's real span (`SourceText.pos`), from the start tag's `<` through the
  end tag's `>`, which is inclusive, with offset and length.
- **M3–M5:** kinds from names, the index's logical attribute values, and document order.
- An element recovery touched gives a warning and is projected.

**The selector (DF3).** `Parsers_Ext.parseMSD` reads the system property `org.sireum.hamr.codegen.parsers.msd`, else
the environment variable `HAMR_MSD_PARSER`, with the values `legacy` (the default) and `robust`. An unknown value
warns and uses the old reader.
- `parseMSDRobust` passes XML syntax errors on as warnings and uses the recovered index.
- It adds the note "The Microkit system description was read with the robust parser" to the report, once per run.

**The consumer (`MicrokitReporterPlugin`).** Both readers now go through guarded lookups.
- `getProtectionDomain(…).get.protection_domains(0)` became a guarded lookup. A missing monitor, or one without a
  child protection domain, gives a warning, and the thread's memory maps are not linked.
- The map lookup no longer takes `.get` of a missing `setvar_vaddr`. Its `halt` became `ReportLookup.unique`: none
  or several give a warning and no link.

**Parity (criterion 5).** `MsdReporterParityTest` has 4 tests, all passing.
- **Corpus:** 183 system descriptions: 43 in resources, 95 in results, and 45 from the bundles, written out with
  their schedule files.
  - The old reader reads 165, with 9,314 elements; all are equal in content and order.
  - Every begin is equal (the `<` of the element's own name), and every end is the old one less one column (DF1 (b)).
  - Every robust position has an offset and a length. No difference fell into another category.
  - On the 18 the old reader rejects (VM board files, initial drafts without a schedule), the robust reader reads or
    warns, without an exception.
- **Differential fixtures:** LF, CRLF, references in attributes, a comment before a tag, a multi-line start tag,
  irqs, setvars, a virtual machine, nested protection domains. Each gives exactly its categories: the old reader's
  begin quirks (another `<` after the tag on the line where it ends; another start tag ending on that line) appear
  only where the source has them.
- **Negative tests:** a dropped memory region or map, reordered protection domains, a changed attribute, a renamed
  domain, dropped channels, and a moved begin are each differences.
- **Damage the old reader rejects:** an unknown element, a missing attribute, a one-ended channel, a missing
  `program_image`, `vcpu`, or `xi:include`, and an unclosed element. Each is projected with its warning. A root other
  than `system` gives a warning and none.
- **The selector:** the default, `robust` with its note, and an unknown value.

**End to end.** MicrokitTests passed 39 of 39 (4 ignored) with each reader, in separate clones of the core, one run
after the other.
- The 40 reports of each run are kept in the review archive (`phase6-tools/reports-legacy-vs-robust/`, with
  `reportdiff.py` and its output).
- The 20 READMEs are byte-identical, since links use only begin lines and those are unchanged.
- The 20 JSON reports differ only by the robust reader's note, and in 169 memory-map positions: the end column one
  less, offset and length filled in. That is DF1 (b), and nothing else.
- No expected output and no tracked file was changed by the runs. Type check clean.

Not reviewed: steps 6–8.

## Codex review of the p6a fixes and steps 6–8 (p6b)

Codex reviewed the p6a fixes and steps 6–8 on 2026-12-23: 4 P1 and 13 P2 (`codex-p6b-review.md` in the archive). It
found the p6a fixes sound apart from the findings below, no defect in `StrTable`, and DF1 (b) and the DF3 selector as
decided. All 17 are fixed (2026-12-23, uncommitted); the owner's direction on finding 6 is recorded under *Decided*.

- **P1:**
  1. **The MSD projection recursed** on nested protection domains. They are now listed in preorder by an explicit
     stack and built bottom-up; 100,000 nested domains project (a new recovery-test case).
  2. **JSON's quote heuristic still ate recoverable values:** `["x"true,42]` lost both later values. A quote now
     continues a string only before a word that is not `true`, `false`, or `null`; before a digit, `-`, a quote, or
     anything else it ends the string. Codegen's `"x"y"` stays one string.
  3. **A TOML quoted key ending in `\`** took the newline and swallowed the next entry. The key scanner now stops
     before an escaped line end, as the value scanner does.
  4. **Recovery changed ownership without saying so.** When an element (XML) or container (JSON) is closed by
     recovery, its direct children are now marked uncertain too, since which of them are its own is not known. Each
     parser tracks every node's last child and previous sibling, so this stays linear. The recovery test now compares
     every XML and JSON item's parent as well. An item whose parent changes must be flagged uncertain by the parser,
     with its new parent's or its own container's extent holding the edit. Two envelope rules are the exceptions,
     where the item's positions must still match:
     - an XML start tag destroyed: its contents are read in the parent;
     - a JSON opener or closer lost or added: the next closer closes a parent early, as in the Phase 5 AADL grids.
- **P2, parsers and the adapter:**
  - TOML's path key is now injective: each segment is length-prefixed, so a quoted key holding U+001F is not a
    dotted key.
  - The MSD projection reads a channel's two children whatever their names, as the old reader does, warning when one
    is not `end`.
  - The reporter requires the monitor `<thread>_MON` and its child protection domain to be unique
    (`ReportLookup.unique`); several give a warning and no link.
  - The quadratic work is gone:
    - the projection's collections are buffers;
    - `CommentMeta`'s pending positional markers are a `StrTable` with an ordered buffer (shared with Rust, C, and
      AADL);
    - repeated `elements(name)`, `elementsNs`, TOML `value(path)` and `table(path)`, and JSON `member` use indexes
      built once. The new shared `StrIndex` is an immutable, stable hash-bucket index built by counting sort, and is
      memoized.
- **P2, tests and oracles:**
  - `MsdReporterParityTest` checks each robust position against an independent scan of the source's start tags,
    which does not use the XML parser:
    - each position must be its own element's span, used once, with matching offset, length, lines, and columns;
    - the old begin must be exactly what its rule gives: the last `<` before the last `>` on the line where the
      start tag ends;
    - only then is a difference given a category.
  - The TOML grid excuses a multi-line container's later lines only when the edit destroys its boundary: before it
    on its line, or its opener.
  - `toml6.py` requires an inline member's path to start with its table's. It treats a `[n]` segment as an index
    only where a header makes it an array-of-tables element, so a quoted key `"[0]"` is a key. Its self-test mutates
    inline paths too.
  - `Oracle6` compares written qualified names (elements and attributes) and each element's namespace declarations.
    StAX does not report a declaration of the predefined `xml` prefix, so that one binding is left out. The self-test
    adds mutations of the robust index itself, before its events are made: a written name, a dropped `xmlns`, an
    attribute's name.
  - Both corpus enumerators read a `.system` file starting with a BOM as XML.
- **New fixtures:**
  - JSON: a missing comma before a literal or number, five forms, with `"x"y"` kept; a recovery-closed array's
    values uncertain.
  - TOML: a quoted key ending in `\`; U+001F in a quoted key.
  - XML: `<open>` before a sibling.
  - MSD: channel children of other names; a DTD-defined entity, the one documented content difference (SAX expands
    it, the robust reader keeps it and warns).
  - Recovery test, scaling: repeated lookups timed apart from the parse, for XML `elements`, TOML `value`, and JSON
    `member`; 2·N positional markers paired in reverse; the MSD projection of many memory regions and many maps.

**Results.** Type check clean.
- Phase 6 classes: `XmlParserUnitTest` 7, `JsonParserUnitTest` 5, `TomlParserUnitTest` 6, `RosInterfaceUnitTest` 5,
  `DataParserRecoveryTest` 6, `DataParserCorpusTest` 1, and `MsdReporterParityTest` 4, all passing.
  - The grids show no failures under the stricter comparison.
  - All 24 scaling cases are between 4.5 and 13.2, where linear is 8. The load average was 26–57, from another
    session's JVMs; one loaded run showed 22.8 for TOML keys, and 8.5 when rerun.
- Classes rerun for the shared `CommentMeta` change, all passing: `RustParserUnitTest` 94, `RustReporterParityTest`
  3, `RustParserRecoveryTest` 3, `CParserUnitTest` 49, `CReporterParityTest` 4, `CParserRecoveryTest` 6,
  `AadlParserUnitTest` 9, `AadlReporterParityTest` 6, `AadlParserRecoveryTest` 8.
- **The oracles,** rerun (`recorded-run-2026-12-23`, replaced): no difference on any corpus file or fixture, and the
  self-tests caught 456, 100, and 503 mutations.
- **MicrokitTests:** 39 of 39 (4 ignored) with each reader. Each run's reports are byte-identical to the step 8
  run's, so the uniqueness guards changed no link.

Not reviewed: these fixes.

## Step 9: limitations and the recorded run (2026-12-23, uncommitted)

### Limitations: XML (§7.4)

- **No DTD, no schema.** The parser reads XML 1.0 and Namespaces 1.0 without a DTD.
  - A DOCTYPE's internal subset is an opaque token; its declarations are not read.
  - An entity reference other than the five predefined ones is kept as written. That is an error without a DOCTYPE;
    with one, it is allowed but not expanded.
  - A DTD's attribute defaults, types, and normalization are not applied.
  - External entities and XInclude are not followed; `xi:include` is an element like any other.
  - No vocabulary is known: Microkit's lives only in the MSD projection.
  - Schema support, a separate layer over the index, waits for a later deliverable (owner, 2026-12-23).
- **Encoding.** Input is decoded text (UTF-8 in practice). The declaration's `encoding` is checked for form, not
  used; a BOM is trivia.
- **Recovery envelope** (`XmlSyntax`'s Scaladoc states it):
  - an end tag that matches nothing is an `Error` node;
  - a mismatched end tag closes up to its element, searched at most `maxSearch` (128) deep, each element it skips
    not closed and uncertain;
  - an element closed by recovery makes its direct children uncertain too (p6b #4);
  - a start tag missing its `>` ends at its last attribute;
  - lexical damage (an unterminated comment, CDATA, PI, DOCTYPE, or quoted value) runs to the end of the input.

  A destroyed start tag (a lost `<` or name) makes its contents part of its parent, unflagged: the parser cannot tell
  a lost start tag from text. Text runs are not compared in the grids: a damaged tag's text joins them.
- **Nesting limit `limits.maxDataNesting` (10,000 by default, configurable; owner, option (a)).** An element beyond
  it is reported and uncertain, and its content through its matching end tag is skipped as one recovered region. The
  parser has no recursion (explicit stacks), and a larger limit reads 200,000 levels whole. The corpus's deepest XML
  is 5 levels.

### Limitations: JSON (§7.5)

- **Modes.** Strict (RFC 8259), `HashComment` (`colcon.meta`), and `Jsonc` (comments and trailing commas).
- **What is not judged.**
  - A lone surrogate escape (`"\ud800"`) is accepted, as RFC 8259's grammar allows, and kept as written.
  - Numbers are checked for form only, not range.
  - Duplicate keys are kept as candidates.
- **Recovery envelope** (`JsonSyntax`):
  - a missing `,` or `:` is assumed; a missing key reads the member without one;
  - a non-string key is taken as the key;
  - a closer that matches nothing is skipped;
  - a mismatched closer closes up to its container, at most `maxSearch` deep;
  - a member inside an array closes the arrays up to its object; a member where a value belongs (or at the top level)
    opens an object without its `{`;
  - a container closed by recovery makes its values uncertain;
  - an unterminated string ends at its line, and an unterminated block comment at the input's end.

  The unescaped-quote heuristic (codegen's templates) continues a string only before a word that is not a literal. A
  lost or added `{`, `[`, `}`, or `]` makes the next closer close another container, so later members are read in
  another one (the Phase 5 AADL grid rule).
- **Nesting limit `limits.maxDataNesting`,** as for XML: a container beyond it, an object missing its `{` included, is
  reported and uncertain, and its content through its matching closer is skipped. A closer that matches nothing inside
  the skipped region ends it only if it matches a container open outside; otherwise it is skipped with the content. The corpus's deepest JSON is 105 levels: an AIR instance model,
  `Initialize_Entrypoint_s_impl_Instance.json`.

### Limitations: TOML (§7.6)

- **TOML 1.0.0 in full,** semantic errors included (redefinitions, tables below values, inline tables extended,
  arrays of tables and other kinds under one name).
- **A leap second (`:60`) is accepted,** as TOML 1.0.0's grammar allows; Python's `tomllib` rejects it.
- **Paths.** An array-of-tables element is the path segment `[n]`, so a quoted key spelled `[n]` reads like an index
  in `value(path)`. The oracle tells them apart by the headers.
- **Recovery envelope: a line.**
  - A line that cannot be read is reported and skipped.
  - An array missing its `]` ends where a line starts a new entry, every open array included.
  - What cannot start a value inside an array is skipped to the next `,` or `]`.
  - An inline table missing its `}` ends at its line.
  - A single-line string ends at its line; a multi-line one runs to the end.
- **Nesting limit `limits.maxNesting` (128)** for arrays and inline tables, reported, the rest of the line skipped.
- **Cargo helpers** read every §7.6 table and written form; `cargoDependencies` rebuilds its tables on each call.

### Limitations: ROS 2 interface files (§7.9)

- **rosidl's jazzy rules, as its `parser.py` has them:**
  - a line is split at its first `#`, inside quotes too;
  - names follow its patterns;
  - array and string bounds are positive;
  - an empty string constant is allowed;
  - a service has exactly one `---` line and an action two, matched exactly.
- **Not checked:** what a field's default or a constant's value is for its type (rosidl converts values; this
  parser keeps them as written), and whether a named type exists.
- **Recovery envelope: a line.** A line without a name is reported and skipped; nothing spans lines.

### Limitations: the MSD adapter

- **Equal to the old reader** on every description it reads (M1, M3–M5), with real positions (DF1 (b)), except:
  - a DTD-defined entity in an attribute is kept as written, with a warning (the one documented content difference);
  - where the old reader throws, the projection warns and goes on, so a damaged or unusual description still gives a
    report.
- **The schedule file is checked to exist, not read,** as before.
- **The default reader stayed `legacy`** (DF3) until Phase 9's switch-over (2026-12-23,
  `RobustParsers-phase9-msd-plan.md`), which made the robust reader the only one and deleted the old reader and the
  selector; the old reader's results are frozen as the parity baseline.

### The recorded run

Each class ran in its own clone of one compiled core (`out/p6-core`), with its own temp folder and log
(`--java -Xmx6g`), on an Apple M3 Max with 16 cores. Other sessions' JVMs kept the load average between 11 and 30.
`testmodes` was empty and `HAMR_REGEN_EXPECTED` unset.
- **Revisions:** codegen `1d710c67` and test `14b34179`, with the Codex p6d fixes uncommitted in the working tree
  (`JsonSyntax`, the two data test classes, the oracle tools), and another session's uncommitted ROS 2 generator
  edits. The p6d fixes changed no code the XML, TOML, ROS 2, and MSD classes or MicrokitTests run, so their logs are
  the p6c run's; the JSON, recovery, and corpus classes and the oracles were rerun.
- **Corpus:** INSPECTA-models at `c2e54413`.
- **Results:** `results/` holds what the test suites last generated, and the resources hold another session's
  untracked `models/Ros2` models. That is why the corpus test reads more files (5,570) than in step 7 (5,406).
- **One frozen manifest (Codex p6c #12, p6d #7):** the corpus test (`HAMR_DATACORPUS_MANIFEST`) and the oracles'
  listing each wrote a manifest of format, label, and SHA-256; they are identical (5,570 inputs). The oracles read
  frozen copies made at listing, and every reader (the JVM comparisons, xmllint on its standard input, tomllib) checked
  each input's hash as it read it: 0 changed, 0 unread. So the oracles compared exactly the contents the corpus test
  parsed. The manifests and the readers' consumed hashes are kept with the run.

| Criterion | XML | JSON | TOML | ROS 2 interfaces |
|---|---|---|---|---|
| 1 No crash | Fuzz: 1,008 mutations, 21 seeds, no crash, all lossless | 1,008 strict and 1,008 JSONC | 1,008 | 1,008 |
| 2 Coverage | 1,847 files (resources, results, bundles), 300,859 tokens, 0 errors, no opaque (no internal subset), recovered, or uncertain token | 691 files (203.7 MB), 10.7 M tokens, 0 errors | 1,374 files, 126,979 tokens, 0 errors | 1,658 files, 13,906 tokens, 0 errors |
| 2 Oracles (DF2) | StAX: events with prefixes, written and local names, namespace declarations as full attribute records, and positions; an explicit `xmlns:xml` against the start tag; xmllint: verdicts; 0 differences on 1,847 corpus files and 38 fixtures | Jackson: tokens and offsets, 0 differences on 691 files and 26 fixtures | tomllib: whole typed trees, value parents, and inline-table ownership by span, 0 differences on 1,374 files and 25 fixtures | 38 rosidl fixtures, 0 disagreements |
| 3 Recovery | Grid 202 edits; inside the envelope 10 damages; outside it 4; 0 failures, parents compared | Grid 104 + 36; inside 10; outside 2; 0 failures | Grid 224; inside 8; outside 2; 0 failures | Grid 64; inside 5; 0 failures |
| 6 Round trip | 210 variants (BOM, NUL, non-BMP, combining, CRLF, CR) and every corpus file under 2 MB byte for byte, all formats |  |  |  |
| 7 Positions | `XmlParserUnitTest` 7 | `JsonParserUnitTest` 5 | `TomlParserUnitTest` 6 | `RosInterfaceUnitTest` 5 |
| 9 Speed | Below |  |  |  |

**MSD adapter (criterion 5).** `MsdReporterParityTest` passes 4 of 4.
- The old reader reads 165 of 183 descriptions, with 9,314 elements, all equal.
- Each position is checked against an independent tag scan, and every old begin is what its rule gives.
- MicrokitTests passes 39 of 39 (4 ignored) with each reader. The 20 READMEs are identical; the 20 JSON reports
  differ only by the robust reader's note and by 169 memory-map ends (DF1 (b)).

**Speed (criterion 9).** Medians of timed rounds after warm-up, on one thread, from the retained run
(`DataParserCorpusTest.log`, after the Codex p6d fixes; the load average was 13.4 at the AIR measurement).
- The parse alone is timed. The text is in memory, the source text is made from it, and the corpus checks are left
  out (Codex p6c #11).
- "With indexes" adds building the lookup indexes the index otherwise builds on first use.

| Measure | Result |
|---|---|
| XML corpus (1,847 files, 3.1 MB) | parse 402 ms; with indexes 503 ms; largest file (`monitor.microkit.system`, 30 KB) 3.3 ms |
| JSON corpus (691 files, 203.7 MB) | parse 10.9 s (53 ms per MB); with indexes 15.0 s |
| TOML corpus (1,374 files, 1.3 MB) | parse 138 ms; with indexes 176 ms; largest file 0.2 ms |
| ROS 2 corpus (1,658 files, 179 KB) | parse 25.7 ms; with indexes 25.0 ms (the two runs' noise exceeds the indexes' cost); largest file 0.1 ms |
| Generated 10,000-line files | XML 78 ms, JSON 61 ms, TOML 28 ms, ROS 2 17 ms, against the one-second target |
| Largest AIR model (14.1 MB, DF5) | 988 ms median, 912 ms min: 702 ms per 10 MB, against one second; held to the target (load 13.4 on 16 cores) |
| Scaling (×8 input; linear 8) | 25 shapes (parse, recovery, lookups, ROS 2 `field(name)` included, markers, the MSD projection), 5.7 to 13.2 (XML mismatched end tags). An earlier run under load gave `json depth` 25.0: its 16,000-level input crosses the nesting limit, so its two sizes do different work (each token still once) |
| Lookups on a built index | XML `elements(name)` 4.5 µs and `path` 8.4 µs (593 nodes); JSON `pointer` 6.3 µs and `member` 0.6 µs (305,691 values); TOML `value(path)` 5.8 µs, `cargoDependencies` 156 µs (rebuilt each call); ROS 2 `field(name)` 0.25 µs (21 entries) and 0.42 µs (5,000 entries) |
| MSD, both readers reading their files (124 descriptions) | old SAX reader 290 ms; robust parse and projection 131 ms |

Runs: `XmlParserUnitTest` 7/7, `JsonParserUnitTest` 5/5, `TomlParserUnitTest` 6/6, `RosInterfaceUnitTest` 5/5,
`DataParserRecoveryTest` 6/6, `DataParserCorpusTest` 2/2 (manifest and benchmark), `MsdReporterParityTest` 4/4. Their
logs are kept in the review archive (`phase6-tools/recorded-run-2026-12-23/`), with MicrokitTests' (each reader,
39/39) and the oracles'. No tracked file was changed by the runs.

### Possible optimizations (not done; owner, 2026-12-23: keep track of them)

1. **The Slang runtime boxes every character and integer it reads.**
   - `ISZ[C]` element access allocates a boxed `C`, and `Z` arithmetic allocates `Z$MP$Long` (`Boxer.lookup`,
     `Boxer.copyMut`).
   - This dominates the JSON parse of the AIR model (async-profiler, cpu and allocation). It is spread over every
     lexer loop, with no single hotspot, and its GC pressure makes identical rounds vary from 0.8 to 2.2 s.
   - Every parser in this family pays it.
2. **`conversions.String.toCis` boxes every character** (Phase 2). `SourceText.create` on 14 MB takes 70 to 170 ms.
3. **The runtime's immutable `HashSMap` and `HashSSet` copy their storage on every update,** so building one entry
   by entry is quadratic. The parsers use `StrTable` (mutable) and `StrIndex` (immutable, built once) instead. A
   runtime fix would help every Slang program.
4. **`ISZ :+` in a loop is quadratic;** the parsers use `Buffer`.
5. **`TomlIndex.cargoDependencies` rebuilds its tables on each call** (160 µs on a 46-key manifest); it could be
   memoized like the other lookups.

### Decided: the data nesting limit (owner, 2026-12-23, option (a))

§4 asks for "a documented, configurable nesting limit; exceeding it produces a diagnostic and a recovered region". The
XML and JSON parsers had none: their explicit stacks bounded depth only by memory. The corpus's deepest XML is 5
levels, and its deepest JSON 105 (an AIR model), close to the shared limit of 128.

The owner chose option (a): a limit of their own.
- `ParserLimits.maxDataNesting`, 10,000 by default, is configurable through `parseWith`.
- An XML element or JSON container beyond it is added, reported ("nested too deep"), and uncertain, and its content
  through its matching closer is skipped as one recovered region. The closers are counted from the tokens, so this is
  linear.
- `DataParserRecoveryTest` parses 200,000 levels:
  - by default, it reports the depth and skips;
  - after the skipped content, the parse continues: a comment after it, and an element after it in the enclosing
    array, are read;
  - with the limit raised to 300,000, it reads the input whole, without an error.
- `JsonParserUnitTest` does the same for 100,000 levels.
- After the change, all seven Phase 6 classes passed again in the recorded run's clones. The AIR model then parsed in
  1,040 ms, or 739 ms per 10 MB, at a load average of 13.6.

## Codex verification of the p6b fixes and step 9 (p6c)

Codex reviewed the p6b fixes, step 9, and the data nesting limit on 2026-12-23: 3 P1 and 9 P2
(`codex-p6c-review.md` in the archive). It found:
- no defect in `StrIndex`, TOML's length-prefixed path keys, or the positional-marker bookkeeping;
- the child-uncertainty propagation sound;
- the AIR load guard checked and met in the retained run;
- criteria 1, 6, and 7, and the MSD adapter's functional parity, not blocked.

It found Phase 6 not ready to close because of the findings below. All 12 are fixed (2026-12-23; codegen `1d710c67`,
test `14b34179`).

- **P1:**
  1. **XML's depth-limit skip** counted a start tag only at its `>`. It now matches tags as the parser does: a start
     tag counts at its name, one missing its `>` included, and an empty-element tag closes it. An end tag closes up to
     its match inside the skipped region, at most `maxSearch` deep. One matching an element open outside instead ends
     the skip before it, which the parser then handles. One matching nothing is skipped. With a limit of 1:
     - in `<r><a><b</b><leak/></a><keep/></r>`, `leak` is inside the skip and `keep` a child of `r`;
     - in `<r><x><a></x><keep/></r>`, `keep` is a child of `r`.
  2. **JSON's depth-limit skip** counted both closer kinds together. Openers now keep their kind on a stack, and a
     closer that matches nothing inside the skipped region ends the skip before it. In `[{],1},2]`, `1` is no exact
     element of the outer array.
  3. **The recovery test's rules were too broad.** An item's parent or uncertainty may now change only where its
     original parent's extent, or its own element's or container's, holds the edit. The candidate's own new parent no
     longer counts. The unflagged exceptions narrow:
     - XML: only the direct children of an element whose `<` or name was edited, not an attribute;
     - JSON: a brace edit only for items whose original container holds it.

     Two negative checks are added, and the comparison must reject both: an XML attribute value edited with an intact
     child element moved to the root; a JSON `]` deleted with a member of an intact later object moved to the root.
     The grids still show no failures.
- **P2:**
  - JSON's implicit `{` recovery respects the nesting limit. Past it, the member's key and `:` are skipped and its
    value is missing.
  - The MSD projection allocates its protection-domain table once per projection, not once per top-level domain.
  - The MSD projection's unexpanded-entity scan looks ahead only over name characters, and goes on after them.
  - Named queries no longer scan:
    - JSON Pointer's object steps go through the member index;
    - XML `childElements(id, name)`, and with it the path query, uses a memoized index by parent and name
      (`byChild`);
    - ROS 2 `field(name)` uses a name index (`byFieldName`).
  - `Oracle6` compares each XML element's and attribute's prefix, written name, and local name. An explicit
    `xmlns:xml` declaration, which StAX does not report, is checked against the start tag's own text. New self-test
    mutations:
    - a local name only, and a prefix only;
    - an `xmlns:xml` dropped, or its value changed.
  - `toml6.py` checks each key's value parent against the key's container (its inline table, or none). Its self-test
    corrupts it.
  - The benchmark times the parse alone (the corpus checks outside it), and the parse with its lookup indexes
    separately. Both MSD readers are timed with their file reads. The speed table above is regenerated from the
    retained log.
  - The corpus test and the oracles now read one frozen manifest: both write format, label, and SHA-256, and the two
    are identical (5,570 inputs).

**Results.** Type check clean.
- Phase 6 classes, all passing, in the recorded run's clones: `XmlParserUnitTest` 7, `JsonParserUnitTest` 5,
  `TomlParserUnitTest` 6, `RosInterfaceUnitTest` 5, `DataParserRecoveryTest` 6, `DataParserCorpusTest` 2, and
  `MsdReporterParityTest` 4. One loaded run of the recovery test gave 31 for XML attributes; a direct measurement
  showed linear time (16,000 to 32,000 attributes: 53 to 116 ms), and the rerun gave 10.7.
- **The oracles** (`recorded-run-2026-12-23`, replaced): no difference on any of the 5,570 inputs or the 89 fixtures,
  and the self-tests caught 559, 100, and 542 mutations.
- **MicrokitTests:** 39 of 39 (4 ignored) with each reader; every report is byte-identical to the step 8 run's.

Codex reviewed these fixes as p6d, below.

## Codex verification of the p6c fixes (p6d)

Codex reviewed the p6c fixes on 2026-12-23: 3 P1 and 5 P2 (`codex-p6d-review.md` in the archive). It found no
defect in:
- the XML depth-limit skip (a start tag missing its `>`, empty elements, outer matches, unmatched end tags, EOF, scope;
  O(tokens × `maxSearch`));
- the MSD projection's fixes;
- the indexed lookups (duplicates, order, keys with `:`, Pointer unescaping);
- the benchmark's workloads and the speed and recorded-run tables.

It found Phase 6 not ready to close because of the findings below. All 8 are fixed (2026-12-23, uncommitted).

- **P1:**
  1. **JSON's depth-limit skip** ended at any closer matching nothing inside the skipped region, even one matching
     nothing outside either. In `{"a":{],"leak":1}}` with a limit of 1, the `]` was then dropped and `leak` read as an
     exact member of the root. Such a closer is now skipped with the content; only one matching a container open
     outside (searched as the parser searches, at most `maxSearch` deep) ends the skip.
  2. **JSON's implicit object past the limit** skipped only the member's key and `:`, so the value's `{` was dropped
     and its members read into the outer object (`{"a":"b":{"leak":1}}`). The object missing its `{` is now added,
     reported, and uncertain like any container past the limit, and its content is skipped through the `}` that closes
     it, with the same closer tracking (`skipNested`, shared with the too-deep container).
  3. **The recovery comparator accepted any new parent** for an item the envelope lets move. It now checks the
     destination too. A changed, unflagged parent must be one of:
     - one the format's envelope names (XML: the destroyed element's parent, the top level for the root; JSON: a
       container whose original extent holds the edit);
     - a container the parser flags whose extent holds the edit;
     - a container with no counterpart in the original (made by recovery, or by the edit's own text) that the parser
       flags or whose extent holds the edit.

     An intact, earlier container the edit is not in is never valid. Each structural check now also requires a parent
     to contain its child. Two negatives are added: an XML child moved into an earlier, closed sibling after its
     parent's `<` is deleted, and a JSON member moved into an intact closed object after a `}` is deleted. Each negative
     first checks that the real edited records pass.
- **P2:**
  - `Oracle6` compares each namespace declaration as a full attribute record (namespace, prefix, written name, local
    name, value), derived on the StAX side from its namespace records. New self-test tampers: a declaration's written
    name, or its prefix.
  - The explicit-`xmlns:xml` check scans the start tag's attributes with their quotes and normalizes values (character
    and entity references, whitespace), and compares every field of the index's record. Self-test fixtures:
    - declaration-like text inside a quoted value, and a declaration whose value has a character reference, give no
      discrepancy;
    - a phantom `xmlns:xml` record beside such text is caught.
  - `toml6.py` checks each key's owner against the source: the innermost inline table whose span holds the key
    (`Oracle6` now dumps key and value spans). A new mutation changes the owner and the value's parent together.
  - The oracles read frozen copies made at listing. Every reader checks each input's hash against the manifest as it
    reads it, and compares that text: the JVM comparisons, xmllint on its standard input, and tomllib. Each writes the
    hashes it consumed.
  - The benchmark records ROS 2 `field(name)` latency on the largest corpus interface and a generated one. The
    recovery test adds its repeated-lookup scaling, and checks that a name in several sections comes back in their
    order.

**Results.** Type check clean. Rerun in their own clones (the other classes' code is unchanged):
- `JsonParserUnitTest` 5 of 5.
- `DataParserRecoveryTest` 6 of 6. The first run failed: the new destination rule rejected valid recovery (a root's
  children at the top level; containers made by recovery or by inserted damage). The rule was widened to the one above,
  and the rerun passes. All grids show 0 failures, all four negatives are rejected, and the scaling ratios are 5.7 to
  13.2 (ROS 2 `field(name)` lookups 7.2).
- `DataParserCorpusTest` 2 of 2: 5,570 files, 0 failures.
- **The oracles** (`recorded-run-2026-12-23`, replaced): no difference on any of the 5,570 inputs or the 89 fixtures.
  - The self-tests caught 564, 100, and 581 mutations.
  - The two manifests are identical, every reader's consumed hashes match them, and 0 inputs changed.
- **MicrokitTests:** not rerun. Nothing on its path changed: the JSON parser has no user outside the parsers.

Not reviewed: these fixes.

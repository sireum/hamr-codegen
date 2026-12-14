# Robust Parsers — Phase 0 Inventory (overview)

Status: delivered 2026-12-14 for `RobustParsers-requirements.md` (Phase 0, §11). Implementer:
Claude; reviewer: Codex. The code part of the spike (shared infrastructure, Rust item-level
parser, clause parsing, performance baseline) is not started.

## Contents

| File | Covers | Size |
|---|---|---|
| `RobustParsers-phase0-verus-inventory.md` | Verus grammar at `d17fbd0`: 106 productions (§4.A–§4.J), lexical rules, precedence table, guide-vs-implementation disagreements. **The authority for Phase 2** (requirements §5.3). | 433 lines |
| `RobustParsers-phase0-languages-inventory.md` | What codegen emits in C, C++, Python, XML, JSON, TOML, CMake, Makefile, ROS 2 interface files, and CAmkES ADL; marker and edit-policy comments; corpus layout. | 1,615 lines |
| `RobustParsers-phase0-gumbo-aadl-sysml-inventory.md` | GUMBOX doc-comment ids, AADL + GUMBO constructs and `ReportUtil.parseAadl`, SysML GUMBO positions and dialect. | 592 lines |

Each detail file cites `file:line` evidence and marks unchecked claims UNVERIFIED; its final
section lists the corrections it proposed for the requirements doc.

## Version pins

| Language | Pin | Source |
|---|---|---|
| Rust + Verus | Verus `d17fbd0`; Rust `1.99.1`; edition 2021; Verus's always-on unstable features | Verus `rust-toolchain.toml`, driver |
| C | C17 + the GNU extensions of §6.2 | codegen compiles C as C99, C11, or compiler default |
| C++ | C++17, ROS 2 Jazzy (GCC 13) reference | codegen sets no `CMAKE_CXX_STANDARD` |
| Python | 3.12 (Jazzy); generated code needs 3.10 | `ros2/Generator.scala` distro targets |
| AADL + GUMBO | OSATE `2.17.0-vfinal`; osate plugin `1.2026.07131214`; GUMBO plugin `1.2026.09042016` | `phantom_versions.properties` |
| SysML + GUMBO | hamr-sysml-parser `4.20260911.6320233` | hamr/sysml pin |
| XML | XML 1.0 (fifth edition) | |
| JSON | RFC 8259, plus a hash-comment mode for `colcon.meta` | |
| TOML | 1.0.0 | |
| CMake | 3.8 (codegen's declared minimum); `block` optional | ROS 2 and CAmkES templates |
| Makefile | GNU make 4.4.1 as the reference for rule-context fixtures | Phase 0 review reproduction |
| ROS 2 interfaces | `.msg` as accepted by Jazzy | |
| CAmkES ADL | **pending**: a verified camkes-tool commit, recorded before Phase 8 (CI uses image `trustworthysystems/camkes:2025_05_22` for dependencies, unpinned `repo sync` for sources) | CI workflow |

## Decisions taken with the owner

- Two rules that no codegen output or user file needs, and that are not cheap, are
  simplified: any `.RECIPEPREFIX` assignment makes the rest of a Makefile uncertain (§7.8),
  and C++ raw strings are lexed on the physical text, with a backslash-newline inside one
  diagnosed (§7.2).
- The inventories live in this folder; the Verus one is authoritative for Phase 2.
- Bugs found in existing code go to `TODO.md` ("Bugs found by the robust-parsers Phase 0
  inventory"), to be fixed separately.

## Corrections applied to the requirements doc

Applied 2026-12-14, before the Codex review of this phase:
- **Markers (§4):** a new *Comment-borne HAMR metadata* rule replaces `// BEGIN MARKER <id>`:
  keyword markers `<c> BEGIN|END <id>` with free-text ids, positional ROS 2 markers paired by
  order, `PLACEHOLDER` lines, edit-policy headers, and caller-supplied region polarity. No
  `/* */` marker form exists.
- **Verus (§5.1, §5.3, §5.5):** pins; the `int`/`nat`/`real` suffixes, `!is`/`!has`, and
  `&&&`/`|||` confined to Verus contexts; the contextual-keyword list; the publish slot and
  modifier order; corrected per-context clause table (loops, `for` iterator names, attribute
  `LoopSpec` order, assertions with provers, `reveal`/`hide`, call-site `atomically`,
  const/static); returns; precedence notes (`old` is a call, `final` is syntax, chained
  comparisons, bullets only at statement start); attribute-form rules (plain-Rust bodies,
  single-token typed returns, `with` shapes and binding rules, `proof_with!` followers,
  `proof_decl!` without initializer, closures and bodiless trait methods as owners,
  `cfg_attr`); further macro containers; new items, Fn fields, clause kinds and owners,
  bindings, and derived artifacts.
- **GUMBO ids (§5.4):** `// invariant <id>`; synthetic `AADL_Requirement`/`Monitor_Requirement`
  ids label every following entry of their list; GUMBOX title-line ids, exact id-line kinds,
  descriptor layout, sharing patterns, and a `section` field on `GumboDocId`; the
  `contracts.rs` doc-id dialect is indexed too.
- **C (§6):** pin; `_Alignof`, `offsetof`, `void f();`, `__has_include` in conditions, `#if`
  in function bodies, split `extern "C"` braces, named arsit macro fixtures; "policy, not
  corpus" labels for constructs codegen never emits.
- **Structural parsers (§7):** per-language pins and emitted-construct lists; AADL
  constructs (`refined to`, arrays, `renames X::all`, feature-level `inverse of`) and GUMBO
  kinds (`alert`, composition properties and bindings) and lexing (strings before `--`);
  C++ constructs codegen emits; Python soft keywords and `meta.py`; XML `xi:include`,
  `<?xml-model?>`, content-based file classification, marker-region lookup; JSON modes and
  14 MB AIR files; Cargo helpers for user manifests; CMake case, whitespace, and
  `rosidl_generate_interfaces`; Makefile rule context, special targets, double-colon rules,
  top-level function calls; `.msg`-only; CAmkES `.idl4` and extra forms; SysML dialect
  (`//` and `//* */` comments, case-sensitive keywords, KerML expressions), position
  conventions, lexer-error and crash handling.
- **Integration and testing (§8, §10):** GUMBOX name lookups and the full list of
  `parseAadl` quirks in the compatibility matrices; corpus construction from the
  `TestResult` bundles, legacy and vendored exclusions, separate GUMBO corpora, and
  non-ignore-aware file walks; criteria 4 and 7 updated.

## Codex review of this phase (2026-12-14)

No P1 findings; eight fixed: GUMBO compositions may repeat (`composition*`); the Verus `for`
pattern is bound in `invariant`, `invariant_except_break`, `decreases`, and the body but not in
`ensures`; `atomic_with_ghost!` and `struct_with_invariants!` are now inventoried in full; the
Rust index carries `Invariant` and `synthetic` on `GumboId`, and `gumboClauses` returns every
entry for an id; `parseAadl`'s `libraryAnnexes` is a snapshot of the libraries seen *so far*;
the camkes-tool source pin is marked pending; CAmkES `connector` definitions can be emitted
(under `USE_CASE_CONNECTORS`); and the Makefile bug count is 23 bundled + 22 on disk. Codex
reproduced the Makefile bug with GNU make 4.4.1 and confirmed the shared infrastructure and
item-level spike can start.

## Open items for Phase 2 and later

- The Verus inventory's UNVERIFIED items (function-level `with` inside `verus!`, `by(prover)`
  and `atomically` inside `#[verus_spec]`, `-> (ghost r: T)`, consecutive `proof_with!`, the
  const-trait spelling at rustc 1.99.1, bindings inside `open_*_invariant!` and
  `*_atomic_update!`) are settled by fixtures when Phase 2 starts.
- The corpus manifest tooling (bundle extraction, per-corpus counts) is part of the spike's
  code; the census scripts the inventories used are not committed.

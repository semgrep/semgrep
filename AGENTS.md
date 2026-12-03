# Semgrep OSS Codebase Overview

This is the home of Semgrep CE (Community Edition).
Semgrep is a fast static analysis tool that searches code,
finds bugs, and enforces secure guardrails and coding standards.

## Architecture

Semgrep is divided in two major components:
1. CLI: a Python command-line interface that handles orchestration, communication with the Semgrep AppSec Platform, and some analysis (notably for Supply Chain). Python code is incrementally being migrated to OCaml via RPC.
2. core: the OCaml engine that handles parsing, pattern matching, and most analysis (`semgrep-core`).

Semgrep core follows a multi-stage pipeline:
1. **Parsing** → Language-specific parsers convert source code to Generic AST
2. **Analysis** → AST is analyzed and optionally converted to IL (Intermediate Language)
3. **Matching** → Pattern matching against rules
4. **Reporting** → Results are filtered, formatted, and reported

### Key Concepts
- **Generic AST**: Unified abstract syntax tree enabling language-agnostic pattern matching
- **IL (Intermediate Language)**: Simplified, lower-level representation for analysis
- **Pattern Matching**: Semantic code matching with metavariables (`$X`) and ellipsis operators (`...`)

### Python-to-OCaml Migration Strategy

The `osemgrep` direct entry point is **deprecated**. The primary entry point for Semgrep is the Python CLI (`semgrep`), which calls into OCaml via RPC. Do not use or rely on `osemgrep` directly.

Functionality is incrementally migrated from Python to OCaml via the RPC library (`src/rpc/`). This allows individual components to be ported in isolation without requiring a full rewrite. When migrating a component, ensure a complete project plan is in place that includes deletion of the existing Python code.

**Language choice for new code:**
- **Default to OCaml** for new functionality.
- **OCaml is preferred** for: parsing, program analysis, performance-sensitive computations, and code that benefits from future refactoring.
- **Python is acceptable** for: interactions with external services (third-party SDKs), code that must closely interact with existing Python code, and similar cases where Python is the pragmatic choice.
- **Lack of OCaml familiarity alone is not a sufficient reason to write new Python code.**
- Do NOT duplicate work across Python and OCaml. Implement in one language only.

## Developer Setup

### Initial Setup

Prerequisites:
- **opam** (OCaml package manager)
- **Dune** (build system)
- **Python 3** and **pip**
- **uv** (Python dependency management)
- **pre-commit** (git hooks)
- **gcc/clang** and standard C toolchain
- **git**, **make**, **bash**

**IMPORTANT**: Run every one of these commands ONCE when initially setting up the
repository. Do not skip any.
```bash
make setup                      # Installs OCaml dependencies and builds tree-sitter runtime
pre-commit install              # Sets up the pre-commit hooks
make all                        # Build OCaml core + Python CLI (includes uv sync)
```

`make setup` must be re-run when dependencies change. It often resolves strange
build errors.

## Repository Etiquette

### Branch Naming
- Use format: `username/brief-description`
- Examples: `brandon/fix-code-actions-hanging`, `yosef/upgrade-cli-deps`
- **IMPORTANT**: All branches must be based off `develop` (or part of a Graphite stack that is ultimately based off `develop`)

### Commits
- Use conventional commits: `feat:`, `fix:`, `chore:`, `test:`, `docs:`
- Keep commits focused and atomic
- Reference issue numbers when applicable
- Run pre-commit on every commit (`pre-commit install` once; never `--no-verify`)

### Changelog
For any nontrivial user-facing change, add an entry under `changelog.d/`. Name the file after the Linear ticket with an appropriate suffix (e.g. `changelog.d/ENGINE-1234.fixed`). Valid suffixes are `.added`, `.changed`, `.fixed`, and `.infra` — see `changelog.d/README` for details.

### Small, stacked PRs
Each PR should do one thing that a reviewer can understand in a single sitting. Large changes must land as a stack of small PRs, each based on the one before it, using Graphite (`gt create`, `gt submit --stack`) or GitHub stacked PRs. Do not open one PR that bundles a whole feature.

- Plan the split before writing code. If a branch has already grown large, restructure it into a stack before opening any PR.
- Every PR in the stack must build and pass tests on its own, so it can be reviewed, merged, and reverted independently.
- Keep mechanical changes (renames, moves, formatting, signature plumbing) in separate PRs from behavior changes.
- A typical order is: preparatory refactors with no behavior change; new code that is not yet called or is behind a flag; the change that turns it on; removal of the old code.
- Tests go in the same PR as the code they test. A changelog entry goes in the PR that introduces the user-facing change.

### Pull Requests
**PR descriptions must be written by a human.** The description shows reviewers that the person submitting the PR understands its purpose and its implementation, even if an agent wrote the code. Agents must not write, draft, or fill in PR descriptions, including text offered for the human to paste. When an agent opens a PR, leave the body as the unmodified template from `.github/pull_request_template.md` (or open it as a draft) and tell the user they need to write the description. An agent may answer the user's questions about the change while they write it.

Guidance for the human author: the "Test plan:" section is for reviewers. Use it to say which tests were added or changed, whether the change needs testing that automated tests and CI do not cover (e.g. manual verification steps), and a short summary of any extra benchmarking. Leave out details about the local machine or environment.

Before submitting:
- Update documentation if relevant
- Add a changelog entry (see above) for nontrivial user-facing changes
- Run `make test` and confirm tests pass
- Flag any security implications to the security team
- Ensure no sensitive information is logged at INFO/WARNING/ERROR levels

See [Contributing docs](https://semgrep.dev/docs/contributing/contributing-code/) for detailed guidelines.

## Development

### Grammar updates

See [`libs/ocaml-tree-sitter-semgrep/doc/add-or-update-grammar.md`](libs/ocaml-tree-sitter-semgrep/doc/add-or-update-grammar.md):
edit `libs/ocaml-tree-sitter-semgrep/lang/upstream-grammars.json`, then
`make test-grammar-<name>` and `make regen-grammar-<dest>` from the repo root.

### Common Commands

**Building:**
- `make core` - Fast build of semgrep-core (use during active development)
- `make all` - Full build including Python CLI setup

**Testing:**
- `make test` - Run OCaml core tests and rules tests
- `make test-all` - Run all tests including Python CLI tests
- `make build-core-test && ./test -s '<filter>'` - Run specific tests matching filter

**After making code changes:**

For OCaml code changes (`src/`):
1. `make core` - Rebuild binaries
2. `make test` - Verify tests pass
3. `make copy-core-for-cli` - Update CLI binaries if needed

For Python CLI changes (`cli/`):
1. Changes take effect immediately if using `cd cli && uv run`
2. `make -C cli test` - Run Python tests

For all changes:
1. `pre-commit run --files /path/to/changed/files` - Run formatters and other pre-commit checks

### Tracing and structured execution logs

- Use OpenTelemetry spans for diagnostic operation timing, parent/child relationships, and failure status. Preserve existing span names and attributes used by telemetry consumers; do not rename spans to supply user-facing messages.
- Use `semgrep.structured_logging.log` (structlog) for explicit, user-facing scan events and typed metadata: scan configuration, progress, rule and dependency breakdowns, findings summaries, skipped targets, warnings, and outcomes. Span lifecycle records alone do not provide this coverage.
- Author meaningful messages at the point where the scan behavior is known. Do not generate user-facing messages from function names, internal span names, or terminal formatting, and do not add a separate event code alongside the message.
- Use lowercase authored messages and dotted attribute keys; preserve original case in paths, rule IDs, and diagnostic text. Pass the message first and bind shared attributes with native structlog APIs:

  ```python
  from semgrep.structured_logging import log

  scan_log = log.bind(**{"scan.id": scan_id})
  scan_log.info("uploading scan results")
  ```

- Choose `info`, `warning`, or `error` for the event's meaning. A non-error span status alone does not establish scan success or distinguish warnings.
- Trace/span IDs may correlate explicit log records with diagnostic spans; correlation must not replace the messages or make structured logging depend on tracing being enabled, sampled, or remotely exported.
- Keep `SEMGREP_LOG_JSON_FILE` opt-in execution logs independent of terminal text and scan-result output. Optional logging failures must not change scan behavior; use the existing logging pipeline and avoid sensitive payloads.

### Development Tools
This project uses **make** for build orchestration. **IMPORTANT: Never invoke `dune` directly for building or testing** — always use the Makefile targets above. The Makefiles handle path resolution for the monorepo layout. Direct `dune` usage is only appropriate for documentation generation:

- `dune build @doc` - Generate `ocamldoc` to `_build/default/_doc/_html`
- `dune build @doc-private` - Generate `ocamldoc` of module implementation to `_build/default/_doc/_html`

## OCaml Code Style Guidelines

### General

 - Avoid mutable data structures. Only use `ref`, `Hashtbl`, etc. for:
   - Interacting with existing code.
   - Performance-sensitive code.
   - Code where mutability genuinely makes it more readable and maintainable.
   - Code that is safe from data races.  Use `Hook` and `SharedMemo` in cases
     where sharing mutable state is truly unavoidable, but avoid if at all
     possible.
 - Avoid the implicit use of polymorphic compare, hash, etc. in complex data
   structures. Prefer instantiations of `Stdlib`'s `Map`/`Set` using
   ppx-generated compare functions, for example.
 - New code uses `Base.Hashtbl.Poly` (or `Hashtbl_.Base` for the `Hashtbl_`
   extension helpers) instead of stdlib `Hashtbl`. Stdlib `Hashtbl` remains
   only at documented exception sites (marshalled tables, custom-equality
   `Hashtbl.Make` functors, order-sensitive tables). Migration of existing
   call sites is in progress.

### `ocamldoc` Guidelines

 - ALWAYS have a preamble documentation that describes what the file does and the general approach / algorithm
   used in it.
 - NEVER document functions and types that are internal to a `.ml` file, unless that file's symbols
   are accessible to other `.ml` files.
 - ALWAYS document functions and types accessible to other source code (including `.mli` symbols),
   except idiomatic type converters (e.g. `x_of_y`).

## Working with Tests

### Rule Tests

 - Put new rule tests (including taint tests) under `tests/rules/`, naming taint tests
   with a `taint_` prefix (e.g. `taint_ocaml_expression_statements.yaml`/`.ml`).
   `tests/tainting_rules/` is legacy; do not add tests there.

### Python Test Markers (CLI)

Every pytest test under `cli/tests/` must carry exactly one speed marker, or
CI's `check-markers` gate fails:

- `@pytest.mark.quick` — under 100 ms
- `@pytest.mark.kinda_slow` — up to 1–2 s
- `@pytest.mark.slow` — more than 1–2 s

### Test Annotations

| Annotation | Meaning | Action |
|------------|---------|--------|
| `ruleid: rule-name` | Expected true positive | Test passes when finding is reported here |
| `todoruleid: rule-name` | Known false negative | **Fix analyzer** to report, then change to `ruleid` |
| `ok: rule-name` | Expected true negative | Test passes when NO finding reported here |
| `todook: rule-name` | Known false positive | **Fix analyzer** to not report, then change to `ok` |

**Test failure messages:**
- "N false negatives" = Missing `ruleid` findings or unexpected passes on `todoruleid`
- "N false positives" = Reporting on `ok:` lines or on unannotated lines

### Debugging Failures

**Quick diagnosis:**
- Multiple similar `todoruleid` annotations → Missing analyzer capability (not a bug)
- Isolated failure → Likely a specific case bug
- Failures across architectural layers → Check full execution path before proposing fixes

## Isolation of Open-Source Components

This repository contains only Community Edition code. NEVER refer to proprietary/Pro code or features
in files in this repository. When working on code here, ALWAYS verify that this separation
is maintained.

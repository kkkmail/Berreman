# 013 — Berreman moved to ASG data version 9, for ASG 1.9.100.6

The operator, 2026-12-07: "update BRM and CLM to be compatible with ASG 1.9.100.6." This is Berreman's half. It
follows Softellect's move, `C:/GitHub/Softellect/specs/0247/.manual/001` (the plan) and `002` (its log), and ASG's
spec 0100 `.manual/001` §13 (DV9-1 to DV9-16). ASG 1.9.100.6 is ASG `specs/0100/.manual/049`.

## Why Berreman was not compatible

- **Data version 8.** ASG reads version 9 only (DV9-1), and its arc boot refuses any other manifest version
  (`run_arc_runner.py`, `SUPPORTED_DATA_VERSION`).
- **Two retired files** (DV9-3): `.user-md/Berreman/arc-runner.user-md` and `.user-md/spec-author.user-md`. ASG's own
  check, `retired_inputs.retired_file_errors`, named both.
- **No `census.regenerate`.** Since 1.9.100.6, a spec-writer cycle on a profile-1 spec starts only with a current
  census (049 F1). Without the block, the census cannot be built, and every such cycle is refused.
- **Nothing else.** `.specrc` holds no retired key (DV9-4) and no retired `tool_agents` role, and there is no
  `.claim-lexicon-json` or root `.constitution-md`.

## What changed

- **`.specrc`.** `data_version` 8 → 9. The `census` block gains `regenerate`: the analysis MSBuild, the solution
  `Berreman/Berreman.slnx`, `dotnet`, SDK 10.0.404, `jobs: auto`, `timeout_seconds: 3600`, beside the existing
  `exclude_paths`. The test suites are not listed: the census derives them from the catalog (049 F3). They are
  `unit-tests`, `constructor-unit-tests`, `ui-smoke`, `ui-tests` and `kit-acceptance`.
- **`.actor-overrides/`**, 21 files (12 actors, 9 collections), laid out as Softellect's: ids prefixed `brm-`,
  TOML frontmatter, `severity = "must"` on every constraint, every body under 40 lines.
  - **`arc-runner.user-md`** becomes eight actors, added to the `system` collection of each of the eight arc roles
    (worker, code judge, both critics, resolver, build repair, postmortem, postmortem reviewer), under the headings
    "Project rules" and "Standing operator rulings":

    | Section | Actor | Kind |
    |---|---|---|
    | Project shape | `brm-project-shape` | context |
    | Build tool | `brm-build` | constraint |
    | Testing procedure | `brm-testing` | constraint |
    | Gates | `brm-gates` | constraint |
    | Code style | `brm-code-style` | constraint |
    | Commit attribution | `brm-commit-attribution` | constraint |
    | Standing operator rulings: preamble, items 1-4, the repository's walls | `brm-standing-rulings` | constraint |
    | Don't ask the user | `brm-dont-ask` | constraint |

  - **`spec-author.user-md`** becomes four actors in the spec author's `system` collection:

    | Section | Actor | Placement |
    |---|---|---|
    | Preamble and "The preliminary spec is the spec's source" | `brm-spec-source` | end of "Authoritative, not exploratory" |
    | Choosing a step's gates | `brm-gates-seam-of-change` | "Effects and gate selection", after `gate-selection-seam-plan-adopt` |
    | Section invariants | `brm-section-invariants` | "Lifecycle", after `section-invariants-every-step` |
    | Sections and steps | `brm-sections-and-steps` | end of "Lifecycle" |

  - **The collections' bases** are the hashes Softellect's collections extend, which lint clean against ASG 1.9.100.6.
- **`.user-md/` is deleted.**
- **`AGENTS.md:506`** points at `.actor-overrides/` in place of `.user-md/`.

## Text changes forced by version 9

- **`brm-gates`:** "(Data version 7.)" is gone from its first sentence.
- **`brm-dont-ask`:** "consistent with `arc-runner.system-md`, with this file" becomes "consistent with these
  project rules". Version 9 deletes `arc-runner.system-md` (DV9-2).
- **`brm-testing`:** the sentence sending spec 0050 from step 0210 to its `.manual/015` is gone (next section).

Every other line is carried as written. That includes the testing bullet that runs the elevation driver with
`powershell`, and the commit-attribution text.

## What was not carried, and why

| Version-8 text | Why |
|---|---|
| The file preambles (usage, where the file lives) | They tell the operator how the file is passed, not a role what to do; version 9 passes actors, not files. |
| The artifacts-folder paragraph | Version 9's defaults state it (`layout-artifacts-folder`, `artifacts-folder-supplied-path`, `artifacts-no-volatile-location`). Its pointer names `arc-runner.system-md`, which version 9 deletes. |
| Critics (`critics: []`) | Berreman declares no project critic; with no `data-project-critics` actor none is read. |
| Operator note | Version 9's defaults state it (`operator-note-hint`, `rulings-bind-override-step` and the rulings fragment). |
| The rulings for spec 0050's steps (0056-0484: `.manual/005`, `006`, `009` to `016`) and spec 0050's ui-smoke deadline | Spec 0050 records no data version 9 in its `.spec-bundle`, so every version-9 command refuses it and every reader skips it (DV9-5). No version-9 role ever runs one of its steps. The rulings stay in `specs/0050/.manual/`. |

## Specs before version 9

`0048` (in authoring, profile 1) and `0050` (handed off) hold `.spec-bundle`s from before version 9, so version 9
refuses them (DV9-5), as Softellect's specs before 0247 are. `0051` holds no bundle yet; the first one a version-9
driver writes records version 9.

## Checks

- `load_specrc` loads `.specrc`, and `retired_file_errors` finds nothing.
- `asg actors lint` reports no diagnostic: 282 `must` constraints, the 271 of before plus the 11 added.
- `asg actors explain --role worker brm-standing-rulings` lists the eight role collections that add it.
  `asg actors explain --role spec-author brm-gates-seam-of-change` places it after `gate-selection-seam-plan-adopt`.
- The census derives the five suites above.
- **The census is built.** `dotnet build Berreman.slnx -c Release` (from `Berreman/`) passed with no error. Then the
  first census of Berreman, a full one, listed all five suites and none failed: `.artifacts/.census/census.sqlite`,
  which git ignores.

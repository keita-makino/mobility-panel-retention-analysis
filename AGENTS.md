# AGENTS.md

This file gives coding agents (Claude Code, Codex) persistent context for this repository. Read it before making changes.

## Project overview

This is a research project applying an **Integrated Choice and Latent Variable (ICLV)** model to **panel attrition** in travel surveys. The outcome is whether respondents who participated in a 2021 travel survey were retained or dropped out by the 2023 follow-up wave.

The work sits at the intersection of discrete choice modeling, structural equation modeling, and survey methodology. Estimation is done with the **Apollo** R package.

Key references:
- La Paix Puello et al. (2017, *Transportation Research Part A*)
- Bollen & Bauldry (2011, *Psychological Methods*) — indicator taxonomy (effect / causal / composite / covariate)
- Ben-Akiva et al. (2002), Vij & Walker (2016) — ICLV foundations
- Kitamura & Bovy (1987), Lugtig (2014), Struminskaya et al. (2022) — panel attrition

Framing distinction: this project **explains** attrition (uses it as the outcome), unlike Puello et al. who **correct for** attrition bias (uses it as an indicator).

## Repository layout

```
settings/
  variables.json        # Data dictionary (variable id, type, levels, role). Keep as JSON.
  model_specs.json      # Model specification. Will eventually move to R/config/model_specs.R.
modules/
  data/                 # Load, filter, recode (one file per variable)
  measurement/          # PCA-based measurement model identification
  iclv/                 # Apollo file generation, structural regression, coefficient output
  apollo.R, index.R     # Entry points
```

## Architectural principles

These are decisions made deliberately. Do not undo them without discussion.

### 1. Dynamic Apollo file generation, but scoped

The repo generates Apollo `.R` files dynamically from `variables.json` + `model_specs.json` + PCA results. **Keep this for parametric variation** (variables added/removed, PCA threshold changed, latent dimension changed, coefficient initial values overwritten from previous runs).

**Do not** try to make one generator handle structurally different model families (e.g. reflective vs formative measurement). That path leads to a 1500-line generator with unreadable conditional branches.

### 2. Model families live side by side, not on branches

Multiple model specifications (reflective ICLV, formative ICLV, ICLV with structural submodel) must coexist on `main` so that all results in the paper are reproducible from a single commit. **Do not** use git branches to separate model families.

Target structure:

```
modules/iclv/
  common/              # Shared: PCA, current_beta handling, equation table builders
  reflective/          # Current iclv (loadings >= 0.3 -> reflective indicator)
  formative/           # Formative / MIMIC version (to be built)
  full_reflective/     # Reflective + structural submodel
```

Dispatch by `model_specs` field (e.g. `family: "reflective"`).

Duplication across families is **acceptable and preferred** over clever abstraction. Research code prioritizes "readable and individually verifiable" over DRY.

### 3. New model families: handwrite first, then templatize

When adding a new model family (e.g. formative):

1. **Write one Apollo file by hand** for the current variable set and get it to estimate successfully.
2. Only after the handwritten file works, identify the parts that vary with variable count/names.
3. Templatize those parts (using `glue` or similar) into a generator under the new family folder.

Do not start by writing a generator. Mixing "generator bugs", "model spec bugs", and "Apollo behavior misunderstandings" in one debugging session is intractable.

### 4. `variables.json` stays as JSON

It is a data dictionary, not a model spec. It changes infrequently, benefits from clean diffs in PR review, and may be reused by non-R tooling (Python preprocessing, paper appendix tables).

### 5. `model_specs` will eventually move to R

`settings/model_specs.json` will migrate to `R/config/model_specs.R` (a named list) **once `targets` is introduced**, to allow fine-grained dependency tracking. Until then, JSON is fine.

### 6. `targets` is not yet introduced

Planned but deferred. Introduce when:
- Estimation runtime makes re-running everything painful, OR
- Multiple model families need to share expensive intermediate results (PCA, recoded data)

Until then, do not add `targets` machinery.

## Current state and known issues

- Reflective ICLV without structural submodel **previously estimated successfully**. Recent edits to `apollo_probabilities` generation broke it; needs to be restored.
- Formative ICLV is **not yet implemented**. Per the indicator taxonomy work, travel behaviors should be assigned as formative/causal indicators (not reflective via PCA loadings as currently done).
- The current `modules/iclv/generate_apollo_file.R` (~563 lines) uses heavy `paste0` + `eval(parse(text = ...))` patterns. When refactoring, prefer building R objects directly (named vectors, lists) over string concatenation, except for the final Apollo file write.

## Refactor roadmap (in order)

1. **Restore reflective estimation**: fix the broken `apollo_probabilities` generation so the previously-working reflective ICLV runs end to end again.
2. **Family split**: rename `modules/iclv/` internals into `modules/iclv/reflective/` and `modules/iclv/common/`, add dispatch on `model_specs$family`.
3. **Formative handwrite**: create one handwritten formative Apollo file and get it to estimate.
4. **Formative generator**: templatize the handwritten file into `modules/iclv/formative/`.
5. **`targets` migration**: introduce `_targets.R`, move `model_specs.json` to `R/config/model_specs.R`.

Work on **one step at a time**, in separate sessions. Do not bundle steps.

## Working on this repo (all agents)

- Before making changes, propose a plan and wait for approval. Do not start editing files immediately.
- When fixing the generator, run the generated Apollo file end-to-end (generation → estimation start) to confirm it parses, even if full estimation is too slow to complete in-session.
- Do not introduce new dependencies without asking.
- Do not reformat unrelated files.
- Commit messages should reference which roadmap step the change belongs to. Work on the Chapter 3 attrition-bias analysis is a separate workstream (see `docs/agents/HANDOFF.md`); use `attrition` instead of a roadmap step there.

## Data access (research data, strict)

- Paths to the research data are in `.env` (gitignored). Never print, copy or commit values from `.env`, `dist/` or `test/`.
- Without explicit permission from the user in the current conversation, do not read respondent-level values. Allowed by default: column names, variable labels and question wording (for example `haven::read_sav(path, n_max = 0)`).
- Aggregates (counts, percent missing, cross-tabulations) need the user's explicit permission for each request. Never output row-level data.
- Never send data or `.env` contents to external services.

## Handoff between agents

Only one agent works in this checkout at a time. Shared state lives in `docs/agents/HANDOFF.md`.

- **Start:** read `docs/agents/HANDOFF.md`, then run `git status` and `git log -5`. If **Active agent** is not `none`, or the working tree has changes the handoff does not describe, stop and ask the user. Otherwise set **Active agent** to yourself.
- **End:** update Status, Decisions, Open questions and Next steps, and set **Active agent** to `none`. Do not commit unless the user asks.
- Do not write names, email addresses, absolute paths or data file paths in the handoff file.

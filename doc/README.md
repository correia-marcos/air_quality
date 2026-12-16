# Documentation

Start with the route that matches your role. New to repository terms such as *baseline*,
*isolated run*, or *plot layers*? Read the [10-term glossary](reference/glossary.md) first.

In this repository, we run automated tests, isolated rebuilds, and reviewed baseline
matches. We argue that all those tools help peer review individually, but they establish
different things: tests check individual functions on toy cases, an isolated rebuild
controls every software layer that can alter how a machine runs the code, and a baseline
match shows computational repeatability on these inputs. Scientific validity is evaluated
through peer review and clear documentation
([why verification has four layers](HOW_TO_RUN.md#verification-what-it-checks-and-how-to-run-it)).

## Routes by reader

| Reader or task | Route |
|---|---|
| **Reviewer / referee** | 1. [Artifact manifest](../config/paper_artifacts.csv) & [run order](guides/run-order.md) *(which script makes each figure and table)* → 2. [Run, verify, and export](HOW_TO_RUN.md) *(how to verify and what a match shows)* → 3. [Data dictionary](reference/data_dictionary.md), [IDW worked example](tutorials/idw_golden_test.md), [outlier cleaning](tutorials/outlier_cleaning.md), and [particulate screening](reference/particulate_quality.md) → 4. [Evidence and decisions](ai/evidence.md) |
| **Student / first encounter** | [Setup & acquisition](guides/setup-and-acquisition.md) → [first run](guides/first-run.md) → [glossary](reference/glossary.md) → [run order](guides/run-order.md) → [data dictionary](reference/data_dictionary.md) → [IDW](tutorials/idw_golden_test.md), [outlier](tutorials/outlier_cleaning.md), and [variance-decomposition](tutorials/variance_decomposition.md) tutorials |
| **Maintainer / release** | [Comparison baseline & rounding rule](guides/verification-baseline.md) → [remaining work](planning/remaining-work.md) → [implementation record](planning/implementation-record.md) → [deletion candidates](planning/deletion-candidates.md) |
| **New contributor** | [Contributing](guides/contributing.md) → [agent instructions](../AGENTS.md) → [architecture](ai/architecture.md) |
| **Procedure audit** | [Human guide](guides/procedure-audit.md) → [canonical workflow](ai/workflows/audit-procedure.md) → [report template](reviews/procedure-template.md) |
| **Supporting research** | [Specification sensitivity](guides/specification-sensitivity.md) *(geographic support, IDW buffer and exponent, education groups)* → [variance decomposition tutorial](tutorials/variance_decomposition.md) → [file map](../scripts/process_data/specification_sensitivity/README.md) |
| **Particulate quality** | [Outlier cleaning, worked by hand](tutorials/outlier_cleaning.md) → [screening and provenance](reference/particulate_quality.md) → [remaining work](planning/remaining-work.md) |
| **Agent setup** | [Git boundary](ai/rules/git-safety.md) → [harness controls](ai/harnesses.md) → [Codex machine policy](ai/harnesses.md#codex-machine-policy) |
| **Repository assessment** | [21 September 2026 review](reviews/repository/2026-09-21.md) → [review catalog](reviews/README.md) |

## Two layers of documentation

The repository separates documents by how often they are read:

- **Human layer** (`README.md`, `doc/guides/`, `doc/tutorials/`, `doc/reference/`,
  `doc/HOW_TO_RUN.md`, `scripts/*/README.md`): short, present-tense explanations for
  referees, students, and coauthors.
- **Record layer** (`doc/planning/`, `doc/reviews/`, `doc/ai/`, `doc/audits/`,
  `doc/notes/`): dated decisions, run measurements, hashes, and agent specifications that
  anchor claims for verification.

## Where documents belong

Following the [Diátaxis](https://diataxis.fr) separation between learning, task steps,
lookup reference, and dated records:

- `guides/`: task-oriented **how-to guides** (`setup-and-acquisition.md`, `run-order.md`,
  `verification-baseline.md`, `specification-sensitivity.md`, `contributing.md`,
  `procedure-audit.md`) and the one-minute starter walkthrough (`first-run.md`).
- `tutorials/`: worked-by-hand **method tutorials** paired with golden regression tests
  (`idw_golden_test.md`, `outlier_cleaning.md`, `variance_decomposition.md`).
- `reference/`: terse **lookup reference** (`glossary.md`, `data_dictionary.md`,
  `particulate_quality.md`).
- `planning/`: dated **records** — implementation history
  ([implementation record](planning/implementation-record.md)),
  [remaining work](planning/remaining-work.md), [deletion candidates](planning/deletion-candidates.md),
  and the [targets migration record](planning/targets-migration.md). Inclusion in
  `planning/` is not implementation authorization.
- `reviews/`: public assessments, report templates, and preserved historical reviews.
- `ai/`: shared agent instructions, rules, roles, workflows, and the
  [evidence index](ai/evidence.md).
- `audits/`, `notes/`, `paper/`: local, git-ignored working folders (only their `README.md`
  files are tracked; see [audit storage](audits/README.md), [notes](notes/README.md), and
  [manuscript storage](paper/README.md)).

Guides, reference pages, READMEs, and `doc/ai/` rules describe the repository as it stands
now; what was different earlier is recorded once, dated and with its size, in the
[implementation record](planning/implementation-record.md)
([documentation rule](../AGENTS.md#writing-documentation)).

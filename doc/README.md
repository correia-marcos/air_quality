# Documentation

Start with the route that matches your task. Computational repeatability, numerical
agreement, scientific validity, and independent reproduction are separate claims.

| Reader or task | Route |
|---|---|
| Student / first encounter | [First run](guides/first-run.md) → [run order](guides/run-order.md) → [data dictionary](reference/data_dictionary.md) → [outlier](reference/outlier_cleaning.md) and [IDW](reference/idw_golden_test.md) worked examples |
| Reviewer / replicator | [Run and verify](HOW_TO_RUN.md) → [comparison baseline](guides/verification-baseline.md) → [artifact manifest](../config/paper_artifacts.csv) → [evidence and decisions](ai/evidence.md) |
| New contributor | [Contributing](guides/contributing.md) → [agent instructions](../AGENTS.md) → [architecture](ai/architecture.md) |
| Procedure audit | [Human guide](guides/procedure-audit.md) → [canonical workflow](ai/workflows/audit-procedure.md) → [report template](reviews/procedure-template.md) |
| Supporting research | [Specification sensitivity](RESOLUTION_SENSITIVITY.md) (geographic support, IDW buffer and exponent, education groups) → [file map](../scripts/process_data/specification_sensitivity/README.md); optional, separate from manuscript production |
| Particulate quality | [Outlier cleaning, worked by hand](reference/outlier_cleaning.md) → [screening and provenance](reference/particulate_quality.md) → [remaining acceptance work](planning/remaining-work.md) |
| Agent setup | [Git boundary](ai/rules/git-safety.md) → [harness controls](ai/harnesses.md) → [Codex machine policy](ai/harnesses.md#codex-machine-policy) |
| Repository assessment | [21 September 2026 review](reviews/repository/2026-09-21.md) → [review catalog](reviews/README.md) |

## Where documents belong

- `guides/`: the first-run tutorial and task-oriented how-to guides.
- `reference/`: definitions and worked analytical reference material.
- `planning/`: dated findings and proposals; inclusion is not implementation authorization.
- `reviews/`: public assessments, report templates, and preserved historical reviews.
- `ai/`: the sole canonical source of shared agent instructions, roles, and workflows.
- `audits/`: local reports, ignored except its README. See [audit storage](audits/README.md).
- `notes/`: local explanatory/research notes, ignored except its README.
- `paper/`: local manuscript sources, ignored except its README.

Guides, reference pages, READMEs and `ai/` rules describe the present. What was different
before goes to the [implementation record](planning/implementation-record.md), dated and
with its size ([rule](../AGENTS.md#writing-documentation)).

[Remaining work](planning/remaining-work.md), [deletion candidates](planning/deletion-candidates.md),
and the [targets proposal](planning/targets-migration.md) retain their original scope and
qualifications. Recheck their evidence before acting. Historical findings are not silently
promoted to current specifications.

`HOW_TO_RUN.md` and `RESOLUTION_SENSITIVITY.md` retain stable entry paths.
Use the maintained destinations linked above; the seven former root redirect pages were
removed on 22 September 2026. The [move ledger](reviews/document-moves.csv) preserves source
paths, revisions, and checksums as historical evidence, not current navigation. Local
evidence links may be unavailable in a clone;
they are not a claim that restricted data or unpublished drafts are distributed.

The [Diátaxis framework](https://diataxis.fr/start-here/) distinguishes learning tutorials,
practical how-to guides, lookup reference and explanation. This repository already has a
[first-run tutorial](guides/first-run.md). Its synthetic example leads into a production
recipe. [HOW_TO_RUN](HOW_TO_RUN.md) explains operational tasks; the data dictionary defines
fields; the architecture explains design choices. Human guides use connected explanations
and links to details. Shared agent rules keep explicit requirements and references concise.
The worked IDW calculation combines explanation and reference; it need not be split merely
to make these categories uniform.

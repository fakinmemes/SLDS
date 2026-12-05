# Use of generative AI

Draft for the team to check and complete. Every statement below must be true
of how the team actually worked before submission.

**Tool:** Claude (Anthropic), via claude.ai.

| Date (2026) | Purpose | Representative prompt | How the output was checked |
| --- | --- | --- | --- |
| 15 Oct | Brainstorm project ideas and locate candidate datasets | "Give me three ideas for a project proposal and provide links to relevant datasets." | Links opened and licences read on the source sites; topic chosen by the team |
| 16 Nov | Simple project plan in R | "Attached is the model and data and formatting code in Python. Convert it to R and give me a simple project plan on what else is needed to be done." | Plan compared against the project brief; threshold rule and validation design agreed by the team |
| 4 Dec | Refactor code into `R/` and `analysis/`; draft report outline | "Reformat the code to make it consistent and clean up unnecessary code bits." | Full pipeline rerun from raw data; results compared with earlier outputs |

## Material AI-generated content

- Most R code in `R/` and `analysis/` was first drafted by the AI from an initial python jupyter nodebook and then run, checked and edited by the team.

## Problems found during checking

- An early version used different fire-feature sets in cross-validation and in the 2024 test, and counted a PM2.5 data-completeness column (`n_hours`) as a fire feature. This was found during code review, fixed in `R/build.R` and `R/models.R`, and the final test was rerun once with the reason recorded in `data_processed/test_run_log.txt`.

No confidential, licensed or personal data was uploaded. All data are public.

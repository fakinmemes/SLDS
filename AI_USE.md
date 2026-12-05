# Use of generative AI

Draft for the team to check and complete. Every statement below must be true
of how the team actually worked before submission.

**Tool:** Claude (Anthropic), via claude.ai.

| Date (2026) | Purpose | Representative prompt | How the output was checked |
| --- | --- | --- | --- |
| 15 Oct | Brainstorm project ideas and locate candidate datasets | "Give me three ideas for a project proposal and provide links to relevant datasets." | Links opened and licences read on the source sites; topic chosen by the team |
| 15 Oct | Draft a sample proposal structure | "Give me a sample proposal based on the required deliverables." | Proposal rewritten by the team; approved by the instructor |
| 16 Nov | Step-by-step project plan in R | "Give me a step by step instruction on how to carry out this project. Assume all code must be done in R." | Plan compared against the project brief; threshold rule and validation design agreed by the team |
| 23–26 Nov | Generate and debug R code for data download, cleaning, feature building, models, validation and diagnostics | e.g. "For 3c, can you generate the code to clean up the data?"; error messages pasted for debugging | Code run on our data; intermediate tables (row counts, class balance, completeness) inspected at each step |
| 4 Dec | Refactor code into `R/` and `analysis/`; draft report outline | "Reformat the code to make it consistent and clean up unnecessary code bits." | Full pipeline rerun from raw data; results compared with earlier outputs |

## Material AI-generated content

- Most R code in `R/` and `analysis/` was first drafted by the AI and then run,
  checked and edited by the team.
- The report outline was AI-drafted; all report text, figures and conclusions
  are the team's.

## Problems found during checking

- An early version used different fire-feature sets in cross-validation and in
  the 2024 test, and counted a PM2.5 data-completeness column (`n_hours`) as a
  fire feature. This was found during code review, fixed in `R/build.R` and
  `R/models.R`, and the final test was rerun once with the reason recorded in
  `data_processed/test_run_log.txt`.
- [Add any other errors you found in AI output and how you fixed them.]

No confidential, licensed or personal data was uploaded. All data are public.

# Step 29. Rows of the revision history (Appendix A.7): editions 1 and 2 of the claims report, the editions of the survey and panel extensions that were
# deposited on the same card, and the row of edition 7. Reads the register of numbers; writes nothing.

ROWS_OLD <- c(
  "| 1 | 21 June 2026 | First edition: cohort and definitions, seven pillars (served prevalence and multimorbidity, co-occurrence, sequence and entry point, potentially preventable admissions, spending, geography, equity), the community comparison with Riskesdas and SKI, limitations. Aggregates built from the BPJS Kesehatan Sample Data, regular sample. |",
  "| 2 | 30 July 2026 | A note on the recording of the second diagnosis in 2015 and 2016 is added to the multimorbidity series, the map of the served rate by province is added, the cost series is rebuilt from the stored aggregates and the half-colour borders of the text boxes are removed. |",
  "| 3 to 6 | 16 August to 8 September 2026 | Editions of the survey and panel extensions of the same work (phenotypes and unmet care, incident multimorbidity in the Indonesian Family Life Survey, cohort change in the cascade of care), deposited on the same card as separate reports. The claims report was not revised. |")

row7 <- paste0("| 7 | 19 November 2026 | ",
  paste0("Rewritten as a paper organised by seven research questions: Introduction, Conceptual framework and hypotheses, Data, Methods, Results, Discussion, Data still required and Answers to the research questions, with an abstract, ", N_REFS, " checked sources, a code map and this history. ",
         "The seven pillars of the earlier edition became the answers to the questions, and every exhibit of the earlier edition is kept (Appendix A.5). Figures carry no title of their own, and the caption holds title, unit, limit and source. ",
         "Every number in the text comes from the number register. The numbers of the exhibits are unchanged: the tables of the new render equal the tables of the earlier edition. ",
         "New in this edition: the check of the stored bundle against the patient file (Appendix A.4), the sensitivity of the entry point to the rule for ties (Appendix A.2), the trend read from 2017, the statement that the count of potentially preventable admissions is an upper bound, and the list of corrections of the text and of limits of the stored values (Appendices A.2 and A.3). ",
         "English wording revised in a language pass with Codex Luna, and every change was read against the earlier text."), " |")

row8 <- paste0("| 8 | 24 November 2026 | ",
  "Reader language: builder terms and references to builder appendices removed from the reader's text; no number changed.", " |")

row9 <- "| 9 | 26 November 2026 | English wording revised throughout under the ARC Editorial Standard (substantive prose edit). Numbers, exhibits and pages unchanged. |"

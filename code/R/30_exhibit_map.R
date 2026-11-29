# Step 30. Exhibit map: where each exhibit of the earlier edition stands in this edition. The new number follows from the order of the labels (fig-, tbl-) in
# the sources, in the order in which the chapters are included. Reads data/exhibit_map_old.csv and the .qmd files; sets EXHIBIT_MAP and writes
# outputs/exhibit_map.csv.
.expand <- function(f) {
  out <- character()
  for (l in readLines(f, warn = FALSE)) {
    m <- regmatches(l, regexec("^\\{\\{< include (.*) >\\}\\}", l))[[1]]
    out <- c(out, if (length(m)) .expand(trimws(m[2])) else l)
  }
  out
}
.all <- .expand("Multimorbidity_JKN_Analysis.qmd")
.app <- which(.all == "# Appendix {.unnumbered}")[1]
.lab <- grep("^#\\| label: (fig|tbl)-", .all)
.d <- data.frame(label = sub("^#\\| label: ", "", .all[.lab]), line = .lab, stringsAsFactors = FALSE)
.d$kind <- ifelse(grepl("^fig-", .d$label), "Figure", "Table")
.d$number <- ave(seq_len(nrow(.d)), .d$kind, FUN = seq_along)
.d$place <- ifelse(.d$line > .app, "Appendix", "Main text")
.old <- read.csv("data/exhibit_map_old.csv", stringsAsFactors = FALSE)
.m <- merge(.old, .d[, c("label", "number", "place")], by = "label", all.x = TRUE)
.m <- .m[order(.m$kind, .m$old_number), ]
EXHIBIT_MAP <- data.frame(`Earlier exhibit` = paste0(.m$kind, " ", .m$old_number, ", ", .m$old_title),
                          `In this edition` = paste0(.m$kind, " ", .m$number, " (", .m$place, ")"), check.names = FALSE)
if (anyNA(.m$number)) stop("exhibit without a label in this edition: ", paste(.m$label[is.na(.m$number)], collapse = ", "))
write.csv(EXHIBIT_MAP, file.path(OUT_DIR, "exhibit_map.csv"), row.names = FALSE)

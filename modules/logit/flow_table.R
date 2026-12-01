# Chapter 3 flow table (the replacement of Table 3.1): first-timers and
# longitudinal respondents from 2021 to the logit and ICLV estimation
# samples, with the reconciliation to the chapter's ICLV numbers. Writes to
# dist/flow_table/<time>/ the workbook, an RDS with the same content and the
# run log. Counts only; it does not estimate anything and does not change
# the database.
#
# Run after index.R has loaded `database` (aggregates; needs the user's
# permission):
#   source("modules/logit/flow_table.R")

flow_table_dir <- file.path("dist", "flow_table", format(Sys.time(), "%Y-%m-%d_%H-%M-%S"))
dir.create(flow_table_dir, recursive = TRUE, showWarnings = FALSE)
flow_table_chapter_path <- file.path("dist", "data", "database_before_gc_fix.sav")
flow_table_delivered_path <- file.path(
  "dist", "deliverable", "2026-11-30_07-08-42", "table1_status_table.rds"
)

flow_table_log <- file(file.path(flow_table_dir, "run_log.txt"), open = "wt")
sink(flow_table_log)
sink(flow_table_log, type = "message")
flow_table_result <- tryCatch(
  {
    cat("Flow table run:", format(Sys.time()), "\n")
    cat("Commit:", system("git rev-parse --short HEAD", intern = TRUE), "\n")
    cat("Uncommitted files:\n")
    print(system("git status --short", intern = TRUE))

    # Table 1 and the logit estimation samples, as in modules/logit/status_table.R.
    specs <- CONFIG$LOGIT_SPECS
    controls <- specs$variables$controls
    for (variable in intersect(names(specs$zero_fill), controls)) {
      controls <- append(controls, unname(specs$zero_fill[[variable]]), after = match(variable, controls))
    }
    predictors <- c(specs$variables$channel, controls, unlist(specs$variables$travel, use.names = FALSE))
    samples <- lapply(
      setNames(specs$models, specs$models),
      function(model) get_logit_estimation_sample(database, model, predictors)
    )
    status_table <- create_status_table_2023(database, samples)

    delivered <- readRDS(flow_table_delivered_path)$table
    deliverable_comparison <- status_table$table %>%
      select(-notes) %>%
      inner_join(delivered %>% select(-notes), by = "row", suffix = c("", ".delivered"))
    for (column in c(names(LOGIT_CHANNELS), "Total")) {
      deliverable_comparison[[column]] <- deliverable_comparison[[column]] -
        deliverable_comparison[[paste0(column, ".delivered")]]
    }
    deliverable_comparison <- deliverable_comparison %>% select(row, all_of(c(names(LOGIT_CHANNELS), "Total")))
    if (nrow(deliverable_comparison) != nrow(delivered) ||
      any(as.matrix(deliverable_comparison[-1]) != 0)) {
      print(deliverable_comparison)
      stop("Table 1 differs from the delivered Table 1 of 2026-11-30.", call. = FALSE)
    }
    cat("\nTable 1 equals the delivered Table 1 of 2026-11-30 in every row.\n")

    flow <- get_flow_panel(database, load_data())
    flow_table <- create_flow_table_2023(flow, samples, status_table, database)

    chapter <- read_sav(
      flow_table_chapter_path,
      col_select = c("meta_response_id", "dv_retention", "eligible_iclv")
    )
    reconciliation <- reconcile_iclv_sample(flow, chapter)

    iclv_variables <- read_csv(
      file.path("dist", "data", "filter_na_summary.csv"),
      show_col_types = FALSE
    )$variable
    iclv_missing <- get_iclv_missing_summary(
      database,
      flow$population & flow$C %in% TRUE & flow$iclv_in_data,
      flow$channel,
      iclv_variables
    )

    table_notes <- c(
      paste(
        "Columns: first-time respondents by 2021 recruitment channel (OP = opinion panel); L-OP and L-Non-OP =",
        "longitudinal respondents by original recruitment (L-Non-OP: 2018 paper, i.e. mail-online and mail-mail,",
        "and convenience; split on the L-Non-OP sheet)."
      ),
      sprintf(
        paste(
          "Left out: %d longitudinal respondents (California, finished) whose recruitment source cannot be traced.",
          "Mail-mail respondents recruited in 2021 are not in the 2021 data file (its channels are opinion panel,",
          "convenience, mail-online and longitudinal), so they are in no column."
        ),
        sum(flow$finished & flow$ca & flow$channel %in% "L, source unknown")
      ),
      paste(
        "The same rules apply to every column, except that A3c (row 2) and the gc rules (row 4) concern OP",
        "first-timers only, and A3d (row 3) leaves out its kept-side rule for longitudinal respondents (see the",
        "row notes). Row 10 is the logits, estimated on first-timers only."
      ),
      paste(
        "Row 11 follows the ICLV's missing-value rule (a respondent missing any model variable is dropped), not",
        "the logits' (a missing category is kept), and uses the variables of the current ICLV build."
      ),
      "- = does not apply."
    )

    print(as.data.frame(flow_table$table %>% select(-notes)))
    cat("\nL-Non-OP:\n")
    print(as.data.frame(flow_table$l_non_op))
    cat("\nChecks:\n")
    print(as.data.frame(flow_table$checks))
    print(as.data.frame(flow_table$table1_comparison))
    cat("\nICLV reconciliation:\n")
    print(as.data.frame(reconciliation$totals))
    print(as.data.frame(reconciliation$reasons))
    print(as.data.frame(reconciliation$outcomes))
    cat("\nICLV missing:\n")
    print(as.data.frame(iclv_missing))

    result <- list(
      flow = flow_table,
      table_notes = table_notes,
      reconciliation = reconciliation,
      iclv_missing = iclv_missing,
      deliverable_comparison = deliverable_comparison
    )
    write_flow_table_2023(result, file.path(flow_table_dir, "flow_table.xlsx"))
    saveRDS(result, file.path(flow_table_dir, "flow_table.rds"))
    cat("\nWritten:", flow_table_dir, "\n")
    result
  },
  error = function(e) {
    cat("Error:", conditionMessage(e), "\n")
    NULL
  },
  finally = {
    sink(type = "message")
    sink()
    close(flow_table_log)
  }
)
message("Flow table: ", flow_table_dir, if (is.null(flow_table_result)) " (failed; see run_log.txt)" else "")

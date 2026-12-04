# Table 1 and Table 2 with the longitudinal respondents, in one workbook:
# the disposition flow table in the chapter's rows (Table 3.1: I, A1-A5, A,
# B1, B2, B, C1-C3, C) and the Table 1 rows it is built from (A1-D9, plus
# E1-E4a to the ICLV estimation sample), both with the columns F-OP, F-CV,
# F-MO, first-time subtotal, L-OP, L-NO and Total; Table 2a (Table 2 of the
# logit workbook: Model A's sample, first-timers only, unchanged); Table 2b
# (the same travel measures on the ICLV estimation sample, in the ICLV's
# channel categories F-OP, F-NO, L-OP, L-NO with subtotal and total). Writes to
# dist/longitudinal_tables/<time>/ the workbook, an RDS with the same content
# and the run log. Counts only; it does not estimate anything and does not
# change the database. The first-time parts are checked against the
# 2026-12-02 Table 1 and logit workbook.
#
# Run after index.R has loaded `database` (aggregates; needs the user's
# permission):
#   source("modules/logit/longitudinal_tables.R")

longitudinal_tables_dir <- file.path(
  "dist", "longitudinal_tables", format(Sys.time(), "%Y-%m-%d_%H-%M-%S")
)
dir.create(longitudinal_tables_dir, recursive = TRUE, showWarnings = FALSE)
longitudinal_tables_table1_path <- file.path(
  "dist", "status_table", "2026-12-02_12-35-52_status_table.rds"
)
longitudinal_tables_logit_path <- file.path(
  "dist", "logit_results", "2026-12-02_12-35-52_logit_results.xlsx"
)

longitudinal_tables_log <- file(file.path(longitudinal_tables_dir, "run_log.txt"), open = "wt")
sink(longitudinal_tables_log)
sink(longitudinal_tables_log, type = "message")
longitudinal_tables_result <- tryCatch(
  {
    cat("Longitudinal tables run:", format(Sys.time()), "\n")
    cat("Commit:", system("git rev-parse --short HEAD", intern = TRUE), "\n")
    cat("Uncommitted files:\n")
    print(system("git status --short", intern = TRUE))

    # Table 1 and the logit estimation samples, as in modules/logit/status_table.R.
    specs <- CONFIG$LOGIT_SPECS
    controls <- specs$variables$controls
    for (variable in intersect(names(specs$zero_fill), controls)) {
      controls <- append(controls, unname(specs$zero_fill[[variable]]), after = match(variable, controls))
    }
    travel_groups <- specs$variables$travel
    predictors <- c(specs$variables$channel, controls, unlist(travel_groups, use.names = FALSE))
    samples <- lapply(
      setNames(specs$models, specs$models),
      function(model) get_logit_estimation_sample(database, model, predictors)
    )
    status_table <- create_status_table_2023(database, samples)

    same_table <- function(a, b) {
      a <- as.data.frame(a)
      b <- as.data.frame(b)
      if (!identical(names(a), names(b)) || nrow(a) != nrow(b)) {
        return(FALSE)
      }
      all(vapply(names(a), function(column) {
        x <- a[[column]]
        y <- b[[column]]
        if (is.numeric(x)) {
          isTRUE(all.equal(as.numeric(x), as.numeric(y), tolerance = 1e-9))
        } else {
          identical(as.character(x), as.character(y))
        }
      }, logical(1)))
    }

    saved_table1 <- readRDS(longitudinal_tables_table1_path)$table
    table1_counts_equal <- same_table(
      status_table$table %>% select(-notes),
      saved_table1 %>% select(-notes)
    )
    if (!table1_counts_equal) {
      stop("Table 1 differs from the 2026-12-02 Table 1.", call. = FALSE)
    }

    flow <- get_flow_panel(database, load_data())
    table1 <- create_status_table_longitudinal(flow, status_table)
    # Table 3.1 counts Table 1 C6 as screened out (user decision, 2026-12-03),
    # which holds only for tied 2023 attempts short of E2.
    c6 <- flow$population & flow$C %in% TRUE & is.na(flow$status)
    c6_tied_short_of_e2 <- all(flow$issue[c6] %in% "tied_attempts" & flow$raw_reached[c6] %in% FALSE)
    if (!c6_tied_short_of_e2) {
      stop(
        "Table 1 C6 holds a case other than tied 2023 attempts short of E2; ",
        "decide where it goes in Table 3.1 first.",
        call. = FALSE
      )
    }
    flow_table <- get_disposition_flow_table(table1)

    table2a <- get_travel_comparison_table(database, samples$A$used_rows, travel_groups)
    saved_table2a <- openxlsx::read.xlsx(longitudinal_tables_logit_path, sheet = "Travel by return")
    table2a_equal <- same_table(table2a, saved_table2a)
    if (!table2a_equal) {
      stop("Table 2a differs from Travel by return in the 2026-12-02 logit workbook.", call. = FALSE)
    }

    table2b <- get_travel_comparison_table_iclv(
      database,
      flow$iclv_complete,
      flow$channel,
      flow$iclv_outcome == 1,
      travel_groups
    )

    # Checks (TRUE = holds). Table 2b's columns are sums of the Table 1 columns.
    e_row <- function(r) {
      x <- unlist(table1$table[table1$table$row == r, c(FLOW_FIRST_TIME, FLOW_LONGITUDINAL)])
      vapply(TRAVEL_ICLV_COLUMNS, function(channels) sum(x[channels]), numeric(1))
    }
    iclv_code <- c(OP = 1, Convenience = 2, `Mail-online` = 2, `L-OP` = 3, `L-Non-OP` = 4)
    iclv_rows <- flow$iclv_complete
    iclv_categories_match <- identical(
      unname(iclv_code[flow$channel[iclv_rows]]),
      as.numeric(haven::zap_labels(database$iv_distribution))[iclv_rows]
    )
    column_sizes <- table2b %>%
      distinct(variable, channel, in_2023, column_n) %>%
      group_by(variable, channel) %>%
      summarise(n = sum(column_n), returned = sum(column_n[in_2023]), .groups = "drop")
    sizes_match <- function(size_column, r) {
      all(vapply(split(column_sizes, column_sizes$variable), function(sizes) {
        all(sizes[[size_column]] == e_row(r)[sizes$channel])
      }, logical(1)))
    }
    percent_sums <- table2b %>%
      group_by(variable, channel, in_2023) %>%
      summarise(total = sum(percent), .groups = "drop")
    checks <- tibble::tribble(
      ~check, ~holds,
      "Table 1 (first-timers) equals the 2026-12-02 Table 1 in every count", table1_counts_equal,
      "Table 1 (first-timers) notes equal the 2026-12-02 Table 1",
      identical(status_table$table$notes, saved_table1$notes),
      "Table 1 (first-timers) identities K1-K7 hold", all(as.matrix(status_table$checks[-1]) == 0),
      "Table 1 with L: first-time columns equal Table 1 in rows A1-D9",
      all(as.matrix(table1$table1_comparison[-1]) == 0),
      "Table 1 with L: identities K1-K10 hold in every column", all(as.matrix(table1$checks[-1]) == 0),
      "Table 3.1: Table 1 C6 is only tied 2023 attempts short of E2 (counted in C3)", c6_tied_short_of_e2,
      "Table 3.1: row arithmetic holds in every column, Table 1 C5 = 0",
      all(as.matrix(flow_table$checks[-1]) == 0),
      "Table 2b: columns equal the ICLV's iv_distribution categories in the ICLV sample", iclv_categories_match,
      "Table 2a equals Travel by return of the 2026-12-02 logit workbook", table2a_equal,
      "Table 2b: same measures as Table 2a", identical(unique(table2b$variable), unique(table2a$variable)),
      "Table 2b: column sizes equal row E4 in every column, for every measure", sizes_match("n", "E4"),
      "Table 2b: in-2023 sizes equal row E4a in every column, for every measure", sizes_match("returned", "E4a"),
      "Table 2b: percentages sum to 100 in every column of every measure",
      all(abs(percent_sums$total - 100) < 1e-9)
    )
    cat("\nChecks:\n")
    print(as.data.frame(checks))

    result <- list(
      flow_table = flow_table,
      table1 = table1,
      table2a = table2a,
      table2b = table2b,
      checks = checks
    )
    write_longitudinal_tables(result, file.path(longitudinal_tables_dir, "longitudinal_tables.xlsx"))
    saveRDS(result, file.path(longitudinal_tables_dir, "longitudinal_tables.rds"))
    cat("\nWritten:", longitudinal_tables_dir, "\n")
    result
  },
  error = function(e) {
    cat("Error:", conditionMessage(e), "\n")
    NULL
  },
  finally = {
    sink(type = "message")
    sink()
    close(longitudinal_tables_log)
  }
)
message(
  "Longitudinal tables: ", longitudinal_tables_dir,
  if (is.null(longitudinal_tables_result)) " (failed; see run_log.txt)" else ""
)

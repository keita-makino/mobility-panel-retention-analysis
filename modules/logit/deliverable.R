# Committee deliverable (instructions §7, item 9: the script and its log or
# output). Runs Table 1 and the logits once from the saved database and
# writes to dist/deliverable/<time>/ the two workbooks, the run log (console
# output, messages and warnings, then sessionInfo()), the Table 1 template
# copy, the code of the current commit (code.zip) and a README. It stops
# when the code differs from the commit, so code.zip is the code that ran.
#
# Run in a fresh R session from the repository root; it sources index.R
# itself (real estimation needs the user's authorization):
#   source("modules/logit/deliverable.R")

local({
  code_paths <- c("index.R", "modules", "settings")
  changed <- system2("git", c("status", "--porcelain", "--", code_paths), stdout = TRUE)
  if (length(changed)) {
    stop(
      "The code differs from the last commit. Commit it first, so code.zip is the code that runs.",
      call. = FALSE
    )
  }
  commit <- system2("git", c("rev-parse", "--short", "HEAD"), stdout = TRUE)
  template <- file.path(".reference", "Ch3_status_table_template_2026-11-30.xlsx")
  if (!file.exists(template)) {
    stop("The Table 1 template copy with the added rows (A3c-A3f, D1-D9, K5-K7) is missing.", call. = FALSE)
  }
  started <- format(Sys.time(), "%Y-%m-%d_%H-%M-%S")
  out_dir <- file.path("dist", "deliverable", started)
  dir.create(out_dir, recursive = TRUE)
  files <- c(
    table1 = "table1_status_table.xlsx",
    logit = "tables2-6_logit_results.xlsx",
    log = "run_log.txt",
    template = "table1_template.xlsx",
    code = "code.zip",
    readme = "README.txt"
  )
  path_of <- function(name) file.path(out_dir, files[[name]])

  # index.R clears the global environment, so the output paths are set in it
  # after index.R has run. Warnings go to the log as they occur.
  run_logged <- function() {
    log <- file(path_of("log"), open = "wt")
    sink(log)
    sink(log, type = "message")
    on.exit({
      sink(type = "message")
      sink()
      close(log)
    })
    withCallingHandlers(
      {
        cat("Chapter 3 attrition-bias analysis: committee deliverable\n")
        cat("Run started:", started, "\n")
        cat("Commit:", commit, "\n")
        cat(R.version.string, "\n")
        cat("\n== index.R (loads the saved database)\n")
        source("index.R")
        cat("\n== Table 1: modules/logit/status_table.R\n")
        assign("status_table_template_path", template, envir = globalenv())
        assign("status_table_output_path", path_of("table1"), envir = globalenv())
        source("modules/logit/status_table.R", echo = TRUE, max.deparse.length = Inf)
        cat("\n== Tables 2-6: modules/logit/logit.R\n")
        assign("logit_output_path", path_of("logit"), envir = globalenv())
        source("modules/logit/logit.R", echo = TRUE, max.deparse.length = Inf)
        cat("\n== sessionInfo()\n")
        print(sessionInfo())
        cat("\nRun finished:", format(Sys.time(), "%Y-%m-%d_%H-%M-%S"), "\n")
      },
      warning = function(w) {
        message("Warning: ", conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
  }
  run_logged()

  file.copy(template, path_of("template"))
  system2("git", c("archive", "--format=zip", "-o", path_of("code"), "HEAD", "--", code_paths))
  writeLines(
    c(
      "Chapter 3 attrition-bias analysis: committee deliverable",
      paste0("Run ", started, ", commit ", commit, "."),
      "",
      "Files",
      paste(
        "- table1_status_table.xlsx: Table 1, the disposition flow of first-time respondents by",
        "channel, carried to the estimation samples (the committee's status table template with",
        "rows A3c-A3f, D1-D9 and K5-K7 added).",
        "table1_status_table.rds holds the same result as an R object."
      ),
      paste(
        "- tables2-6_logit_results.xlsx: Table 2 (2021 travel by presence in the 2023 data),",
        "Table 3 (Model A), Table 4 and 4a (Models B1 and B2), Table 5 (likelihood-ratio tests),",
        "Table 6 (predictions vs results; the verdicts are to be filled in) and its detail, all",
        "models on one sheet, then the plain sheets with unrounded values."
      ),
      "- run_log.txt: console output, messages and warnings of the run, then sessionInfo().",
      paste(
        "- code.zip: index.R, modules/ and settings/ at the commit above. The estimation script is",
        "modules/logit/logit.R, Table 1 is modules/logit/status_table.R, and this run is",
        "modules/logit/deliverable.R."
      ),
      "- table1_template.xlsx: the template copy that Table 1 fills.",
      "",
      paste(
        "To rerun: in the repository, with the research data in place (not included here), start R",
        "in the repository root and run source(\"modules/logit/deliverable.R\"). It loads the saved",
        "database, or rebuilds it from the data files."
      )
    ),
    path_of("readme")
  )
  message("Deliverable written: ", out_dir)
  assign("deliverable_dir", out_dir, envir = globalenv())
})

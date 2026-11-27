write_logit_inventory_xlsx <- function(inventory, path, overwrite = FALSE) {
  if (file.exists(path) && !overwrite) {
    stop("The Excel file already exists. Choose a new path or set overwrite = TRUE.", call. = FALSE)
  }

  counts_wide <- function(counts, row_label) {
    if (is.null(counts)) return(NULL)
    tibble::rownames_to_column(as.data.frame.matrix(as.matrix(counts)), row_label)
  }

  travel <- inventory$travel_by_channel_and_return
  travel_percent <- lapply(travel, function(tab) logit_travel_xlsx_cross_tab(tab$percent / 100))
  travel_counts <- lapply(travel, function(tab) logit_travel_xlsx_cross_tab(tab$count))
  survey <- inventory$survey_travel
  mode_tabs <- inventory$monthly_modes_by_use
  if (length(mode_tabs)) {
    names(mode_tabs) <- paste("Monthly modes by", gsub("_", " ", sub("^logit_", "", names(mode_tabs))))
  }
  survey_cross_tabs <- c(list(
    "Bus frequency by rail frequency" = survey$bus_by_rail,
    "Commute frequency by remote-work frequency" = survey$commute_by_remote
  ), mode_tabs)
  survey_cross_tabs <- lapply(Filter(Negate(is.null), survey_cross_tabs), function(tab) {
    axes <- dimnames(tab)
    dimnames(tab) <- lapply(axes, function(labels) {
      labels[is.na(labels)] <- "Not recorded"
      gsub(" +", " ", labels)
    })
    counts_wide(tab, gsub("_", " ", names(axes)[1L]))
  })

  survey_checks <- Filter(length, list(
    recent_shared_mobility = survey$recent_shared_mobility,
    online_order_blanks = survey$order_blanks,
    order_totals_over_30 = c(n = survey$order_totals_over_30),
    weekly_vmt_adjustment = inventory$vmt_adjustment,
    walking_days_q15b = survey$walking_days,
    bicycling_days_q15d = survey$bicycling_days
  ))
  survey_checks <- imap_dfr(survey_checks, function(values, check) {
    data.frame(check = check, measure = names(values), n = as.numeric(values))
  })

  sheets <- list(
    "Variable Inventory" = inventory$variables,
    "Status by Channel" = counts_wide(inventory$status_2023_tables$status_by_channel, "status"),
    "SO by Reason" = counts_wide(inventory$status_2023_tables$so_by_reason, "reason"),
    "Disposition Details" = logit_disposition_xlsx_rows(inventory$disposition),
    "Category Counts" = bind_rows(inventory$category_counts, .id = "variable"),
    "Travel by Retention" = travel_percent,
    "Travel Counts" = travel_counts,
    "Survey Cross-tabs" = survey_cross_tabs,
    "Candidate Missingness" = inventory$candidate_missingness,
    "Missing Rule" = inventory$missing_rule$rule,
    "Missing Exclusions" = inventory$missing_rule$exclusions,
    "Work Item Display" = inventory$work_item_display,
    "Numeric Input Checks" = survey$typed_numbers,
    "Numeric Input Detail" = survey$typed_number_details,
    "Other Survey Checks" = survey_checks
  )
  sheets <- Filter(function(sheet) {
    if (is.data.frame(sheet)) ncol(sheet) > 0L else length(sheet) > 0L
  }, sheets)

  wb <- openxlsx::createWorkbook()
  header <- openxlsx::createStyle(
    fgFill = "#17324D", fontColour = "#FFFFFF", textDecoration = "bold", valign = "center"
  )
  percent <- openxlsx::createStyle(numFmt = "0.0%")
  wrapped <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
  text_widths <- c(source = 47, question = 38, coding = 46, notes = 52)
  for (name in names(sheets)) {
    tab <- sheets[[name]]
    if (!is.data.frame(tab)) {
      write_logit_cross_tab_sheet(wb, name, tab, percentages = name == "Travel by Retention")
      next
    }
    percent_columns <- grep("^percent", names(tab))
    tab[percent_columns] <- lapply(tab[percent_columns], function(value) value / 100)

    openxlsx::addWorksheet(wb, name, gridLines = FALSE)
    openxlsx::writeData(wb, name, tab, headerStyle = header,
                        withFilter = nrow(tab) > 0L && name != "Disposition Details")
    openxlsx::freezePane(wb, name, firstRow = TRUE)
    openxlsx::setColWidths(wb, name, cols = seq_len(ncol(tab)), widths = "auto")

    if (nrow(tab) > 0L && length(percent_columns)) {
      openxlsx::addStyle(wb, name, percent, rows = seq_len(nrow(tab)) + 1L,
                         cols = percent_columns, gridExpand = TRUE, stack = TRUE)
    }
    columns_to_wrap <- intersect(names(text_widths), names(tab))
    if (name == "Variable Inventory" && nrow(tab) > 0L && length(columns_to_wrap)) {
      long_columns <- match(columns_to_wrap, names(tab))
      row_lines <- rep(1L, nrow(tab))
      for (column in columns_to_wrap) {
        lines <- strwrap(ifelse(is.na(tab[[column]]), "", tab[[column]]),
                         width = text_widths[[column]] - 4L, simplify = FALSE)
        row_lines <- pmax(row_lines, lengths(lines))
      }
      openxlsx::setColWidths(wb, name, cols = long_columns, widths = text_widths[columns_to_wrap])
      openxlsx::addStyle(wb, name, wrapped, rows = seq_len(nrow(tab)) + 1L,
                         cols = long_columns, gridExpand = TRUE, stack = TRUE)
      openxlsx::setRowHeights(wb, name, rows = seq_len(nrow(tab)) + 1L, heights = 15 * row_lines)
    }
    if (name == "Disposition Details") {
      definition_col <- ncol(tab)
      openxlsx::setColWidths(wb, name, cols = c(1L, definition_col), widths = c(43, 70))
      note_rows <- which(!is.na(tab$definition)) + 1L
      openxlsx::addStyle(wb, name, wrapped, rows = note_rows, cols = definition_col, stack = TRUE)
      openxlsx::setRowHeights(wb, name, rows = note_rows, heights = 30)
    }
  }

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  openxlsx::saveWorkbook(wb, path, overwrite = overwrite)
  return(invisible(path))
}

logit_travel_xlsx_cross_tab <- function(tab) {
  axes <- dimnames(tab)
  retained <- case_when(
    axes[[3]] %in% c("1", "TRUE") ~ "Retained",
    axes[[3]] %in% c("0", "FALSE") ~ "Not retained",
    TRUE ~ "Unknown retention"
  )
  channel <- axes[[2]]
  column_labels <- paste(rep(channel, each = length(retained)),
                         rep(retained, times = length(channel)), sep = "\n")
  categories <- coalesce(axes[[1]], "Not recorded")
  wide <- matrix(
    as.numeric(aperm(tab, c(1L, 3L, 2L))),
    nrow = length(categories), ncol = length(column_labels),
    dimnames = list(categories, column_labels)
  )
  return(tibble::rownames_to_column(as.data.frame.matrix(wide), "Category"))
}

write_logit_cross_tab_sheet <- function(wb, sheet, tables, percentages) {
  openxlsx::addWorksheet(wb, sheet, gridLines = FALSE)
  heading <- openxlsx::createStyle(fontColour = "#17324D", textDecoration = "bold", fontSize = 12)
  header <- openxlsx::createStyle(
    fgFill = "#17324D", fontColour = "#FFFFFF", textDecoration = "bold",
    halign = "center", valign = "center", wrapText = TRUE
  )
  number_style <- openxlsx::createStyle(numFmt = if (percentages) "0.0%" else "#,##0")
  title_row <- 1L
  for (name in names(tables)) {
    tab <- tables[[name]]
    header_row <- title_row + 1L
    openxlsx::writeData(wb, sheet, name, startRow = title_row, colNames = FALSE)
    openxlsx::addStyle(wb, sheet, heading, rows = title_row, cols = 1L)
    openxlsx::writeData(wb, sheet, tab, startRow = header_row, headerStyle = header)
    openxlsx::setRowHeights(wb, sheet, rows = header_row, heights = 34)
    if (nrow(tab) > 0L && ncol(tab) > 1L) {
      openxlsx::addStyle(wb, sheet, number_style, rows = header_row + seq_len(nrow(tab)),
                         cols = seq.int(2L, ncol(tab)), gridExpand = TRUE)
    }
    title_row <- header_row + nrow(tab) + 2L
  }
  n_columns <- max(vapply(tables, ncol, integer(1)))
  openxlsx::setColWidths(wb, sheet, cols = seq_len(n_columns),
                          widths = c(33, rep(21, n_columns - 1L)))
}

logit_disposition_xlsx_rows <- function(counts) {
  if (is.null(counts)) return(NULL)

  no_invitation_records <- counts$unknown_invitation == counts$first_time
  no_bounce_records <- counts$unknown_bounce == counts$consented
  counts[no_invitation_records, c("invited", "invitation_mismatch")] <- NA_real_
  counts[no_bounce_records, "bounced"] <- NA_real_

  labels <- c(
    first_time = "Eligible first-time respondents",
    no_email = "No email recorded",
    opted_out = "Opted out of recontact",
    consented = "Consented to recontact",
    unknown_consent = "Consent status unknown",
    started = "Started the survey (consenters)",
    not_started = "Did not start (consenters)",
    unknown_start = "Start status unknown (consenters)",
    returned = "In the retained file",
    started_unqualified = "Started, absent from retained file",
    invited = "Known invited",
    unknown_invitation = "Invitation status unknown",
    invitation_mismatch = "Invitation and consent mismatch",
    nonconsenter_in_2023 = "Non-consenters with a 2023 record",
    bounced = "Known bounced invitations",
    unknown_bounce = "Bounce status unknown (consenters)"
  )
  definitions <- c(
    started_unqualified = "Includes breakoffs, quality exclusions and started responses without a final status.",
    invited = "Blank where invitation records are unavailable.",
    invitation_mismatch = "Blank where invitation records are unavailable.",
    bounced = "Blank where bounce records are unavailable."
  )

  rows <- as.data.frame.matrix(t(counts[names(labels)]))
  rows <- tibble::rownames_to_column(rows, "measure")
  rows$definition <- unname(definitions[rows$measure])
  rows$measure <- unname(labels[rows$measure])
  return(rows)
}

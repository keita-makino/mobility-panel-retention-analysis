compute_comments_sentiment <- function(df) {
  print("Computing comments variable")

  model_name = "gemma4:e4b"

  prompt_template <- function(text) {
    paste0(
      "The text after \"Comment: \" is a free-entry text input as a comment at the end of a travel survey.\n",
      "Analyze the text and reply the following properties specified after \"Fields: \", with ONLY a raw JSON object.\n",
      " Do not use markdown, code blocks, or any explanation. Do not output numeric values as strings.\n\n",
      "Fields:\n",
      "- survey_sentiment: float, -1.000 to +1.000 (toward survey experience) with 3 decimals\n",
      "- transport_mention (i.e., reference to transportation-related topics): integer, 0 (no) / 1 (yes)\n",
      "- reparticipation (i.e., willingness to participate in the survey again): integer, -1 (negative) / 0 (not mentioned) / 1 (positive)\n",
      "- altruistic (i.e., positive indication to help others): integer, 0 (no) or 1 (yes)\n\n",
      "Comment: ",
      text
    )
  }

  get_res = function(text, max_iter = 5) {
    temperature <- 0
    for (i in seq_len(max_iter)) {
      resp <- query(
        prompt_template(text),
        model = model_name,
        screen = FALSE,
        options = list(temperature = temperature)
      )
      result <- tryCatch(
        resp[[1]]$message$content %>% fromJSON(flatten = TRUE) %>% as_tibble(),
        error = function(e) NULL
      )
      if (!is.null(result)) {
        return(result)
      }
      message(glue("Retry {i}: JSON parse failed, raising temperature"))
      temperature <- temperature + 0.3
    }
    warning("All retries failed")
    return(NULL)
  }

  out_path <- file.path("dist", "llm", "comments_sentiment_results.jsonl")

  already_done <- if (file.exists(out_path)) {
    readLines(out_path) %>%
      map_chr(~ fromJSON(.)$meta_response_id)
  } else {
    character(0)
  }

  df_comments <- df %>%
    filter(!is.na(en03_comment) & en03_comment != "-99999") %>%
    select(meta_response_id, en03_comment) %>%
    mutate(index = row_number()) %>%
    filter(!meta_response_id %in% already_done)

  df_comments %>%
    pwalk(function(meta_response_id, en03_comment, index) {
      Sys.sleep(0.5)
      print(paste("Processing:", index, "/", nrow(df_comments)))
      res <- get_res(en03_comment)
      if (!is.null(res)) {
        bind_cols(tibble(meta_response_id = meta_response_id), res) %>%
          as.list() %>%
          toJSON(auto_unbox = TRUE) %>%
          write(out_path, append = TRUE)
      }
    })

  results <- readLines(out_path) %>%
    map(~ fromJSON(.) %>% as_tibble()) %>%
    list_rbind() %>%
    rename_at(
      vars(-meta_response_id),
      ~ paste0("eng_", .x)
    ) %>%
    mutate(
      eng_transport_mention = eng_transport_mention + 1, # shift to 1/2
      eng_reparticipation = eng_reparticipation + 2, # shift to 1/2/3
      eng_altruistic = eng_altruistic + 1 # shift to 1/2
    )

  df_recoded <- df %>%
    left_join(results, by = "meta_response_id") %>%
    mutate(
      eng_comment = case_when(
        is.na(eng_survey_sentiment) &
          is.na(eng_transport_mention) &
          is.na(eng_reparticipation) &
          is.na(eng_altruistic) ~ 1,
        TRUE ~ 2
      ),
    )

  return(
    df_recoded
  )
}

compute_comments_sentiment <- function(df) {
  print("Computing comments variable")

  if (
    file.exists(file.path("dist", "llm", "comments_sentiment_results.json"))
  ) {
    results <- fromJSON(
      file.path("dist", "llm", "comments_sentiment_results.json"),
      flatten = TRUE
    )$results %>%
      as_tibble() %>%
      rename_with(~ str_remove(., fixed("response.")), starts_with("response."))
  } else {
    model_name = "gemma4:e4b"

    prompt_template <- function(text) {
      paste0(
        "The text after \"Comment: \" is a free-entry text input as a comment at the end of a travel survey.\n",
        "Analyze the text and reply the following properties specified after \"Fields: \", with ONLY a raw JSON object.\n",
        " Do not use markdown, code blocks, or any explanation.\n\n",
        "Fields:\n",
        "- survey_sentiment: float -1.000 to +1.000 (toward survey experience, 0 if not mentioned)\n",
        "- transport_mention (i.e., reference to transportation-related topics, experiences, or issues): 0 (no mention) / 1 (brief) / 2 (substantial)\n",
        "- reparticipation (i.e., willingness to participate in the survey again): -1 (negative) / 0 (not mentioned) / 1 (positive)\n",
        "- altruistic: 0 or 1\n\n",
        "Comment: ",
        text
      )
    }

    results <- pmap_df(
      df %>%
        filter(!is.na(en03_comment) & en03_comment != "-99999") %>%
        select(meta_response_id, en03_comment) %>%
        mutate(index = row_number()),
      function(meta_response_id, en03_comment, index) {
        Sys.sleep(0.5)
        print(paste("Processing:", index))
        resp <- query(
          prompt_template(en03_comment),
          model = model_name,
          screen = FALSE,
          options = list(temperature = 0)
        )
        return(
          tibble(
            meta_response_id = meta_response_id,
            response = resp[[1]]$message$content %>%
              fromJSON(flatten = TRUE) %>%
              as_tibble()
          ) %>%
            rename_with(~ str_remove(., "response$"), starts_with("response$"))
        )
      }
    )

    list(model_name = model_name, results = results) %>%
      toJSON() %>%
      writeLines(file.path("dist", "llm", "comments_sentiment_results.json"))
  }

  df_recoded <- df %>%
    left_join(results, by = "meta_response_id") %>%
    mutate(
      ind_comment = case_when(
        is.na(ind_survey_sentiment) &
          is.na(ind_transport_mention) &
          is.na(ind_reparticipation) &
          is.na(ind_altruistic) ~ 1,
        TRUE ~ 2
      ),
      ind_survey_sentiment = replace_na(ind_survey_sentiment, 0),
      ind_transport_mention = replace_na(ind_transport_mention, 1),
      ind_reparticipation = replace_na(ind_reparticipation, 1),
      ind_altruistic = replace_na(ind_altruistic, 1)
    )

  return(
    df_recoded
  )
}

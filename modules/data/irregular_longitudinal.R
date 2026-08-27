output_irregular_longitudinal_recode <- function(df) {
  df_uid_19y <- read_sav(file.path(CONFIG$OLD_DATA_WITH_UID_DIR_PATH, "annual-2019.sav")) %>%
    select(meta_response_id = ResponseId, meta_external_reference = ExternalReference) %>%
    mutate(UID = NA, channel = "o", wave = "2019ya_uid", channel = "o")
  df_uid_20s <- read_sav(file.path(CONFIG$OLD_DATA_WITH_UID_DIR_PATH, "covid19-2020s-merged.sav")) %>%
    select(UID, CID, meta_response_id, meta_external_reference) %>%
    mutate(wave = "2020s", channel = case_when(
      str_sub(CID, 1, 1) == "1" ~ "l",
      str_sub(CID, 1, 1) == "2" ~ "o",
      str_sub(CID, 1, 1) == "3" ~ "c",
      TRUE ~ NA_character_
    )) %>%
    select(-CID)
  df_uid_20f <- read_sav(file.path(CONFIG$OLD_DATA_WITH_UID_DIR_PATH, "covid19-2020f-merged.sav")) %>%
    select(UID, CID, meta_response_id, meta_external_reference) %>%
    mutate(wave = "2020f", channel = case_when(
      str_sub(CID, 1, 1) == "1" ~ "l",
      str_sub(CID, 1, 1) == "2" ~ "o",
      str_sub(CID, 1, 1) == "3" ~ "c",
      TRUE ~ NA_character_
    )) %>%
    select(-CID)
  df_nouid_19ya <- read_sav(file.path(CONFIG$OLD_DATA_NO_UID_DIR_PATH, "annual-19.sav")) %>%
    select(meta_response_id = ResponseId, meta_external_reference = ExternalReference) %>%
    mutate(UID = NA, CID = NA, wave = "2019ya_nouid", channel = "o")
  df_nouid_20sl <- read_sav(file.path(CONFIG$OLD_DATA_NO_UID_DIR_PATH, "covid-s20-l.sav")) %>%
    select(meta_response_id = ResponseId, meta_external_reference = ExternalReference) %>%
    mutate(UID = NA, CID = NA, wave = "2020sl_nouid", channel = "l")
  df_nouid_20so <- read_sav(file.path(CONFIG$OLD_DATA_NO_UID_DIR_PATH, "covid-s20-o.sav")) %>%
    select(meta_response_id = ResponseId, meta_external_reference = ExternalReference) %>%
    mutate(UID = NA, CID = NA, wave = "2020so_nouid", channel = "o")
  df_nouid_20sc <- read_sav(file.path(CONFIG$OLD_DATA_NO_UID_DIR_PATH, "covid-s20-c.sav")) %>%
    select(meta_response_id = ResponseId, meta_external_reference = ExternalReference) %>%
    mutate(UID = NA, CID = NA, wave = "2020sc_nouid", channel = "c")
  df_nouid_20fl <- read_sav(file.path(CONFIG$OLD_DATA_NO_UID_DIR_PATH, "covid-f20-l.sav")) %>%
    select(meta_response_id = ResponseId, meta_external_reference = ExternalReference) %>%
    mutate(UID = NA, CID = NA, wave = "2020fl_nouid", channel = "l")
  df_nouid_20fo <- read_sav(file.path(CONFIG$OLD_DATA_NO_UID_DIR_PATH, "covid-f20-o.sav")) %>%
    select(meta_response_id = ResponseId, meta_external_reference = ExternalReference) %>%
    mutate(UID = NA, CID = NA, wave = "2020fo_nouid", channel = "o")
  df_nouid_20fc <- read_sav(file.path(CONFIG$OLD_DATA_NO_UID_DIR_PATH, "covid-f20-c.sav")) %>%
    select(meta_response_id = ResponseId, meta_external_reference = ExternalReference) %>%
    mutate(UID = NA, CID = NA, wave = "2020fc_nouid", channel = "c")

  df_ids <- bind_rows(
    df_uid_19y,
    df_uid_20s,
    df_uid_20f,
    df_nouid_19ya,
    df_nouid_20sl,
    df_nouid_20so,
    df_nouid_20sc,
    df_nouid_20fl,
    df_nouid_20fo,
    df_nouid_20fc
  ) %>%
    distinct(meta_response_id, .keep_all = TRUE)

  df_to_decode <- df %>%
    filter(meta_distribution_channel == "longitudinal" & meta_external_reference != "") %>% # nolint
    filter(UID %>% str_sub(4, 4) == "L") %>%
    select(UID, meta_response_id, meta_external_reference, meta_distribution_channel) %>%
    mutate(recoded_results = NA_character_)

  classify_2018_uid <- function(str_to_check) {
    if (str_to_check %>% nchar() == 6) {
      return("2019-opinion")
    }

    if (str_to_check %>% str_sub(1, 1) %in% c("1")) {
      return("2018-opinion")
    } else if (str_to_check %>% str_sub(1, 1) %in% c("2", "3")) {
      return("2018-longitudinal-2015-opinion")
    } else if (str_to_check %>% str_sub(1, 1) %in% c("4")) {
      return("2018-mail-online")
    } else if (str_to_check %>% str_sub(1, 1) %in% c("5")) {
      return("2018-mail-mail")
    } else {
      return("invalid-2018")
    }
  }

  classify_2020_record <- function(record_to_check) {
    if (record_to_check$channel == "o") {
      return(paste0("opinion-", record_to_check$wave))
    } else if (record_to_check$channel == "c") {
      return(paste0("convenience-", record_to_check$wave))
    } else if (record_to_check$channel == "l") {
      if (is.na(record_to_check$meta_external_reference) | record_to_check$meta_external_reference == "") {
        return(paste0("invalid-longitudinal-", record_to_check$wave))
      } else {
        print(paste0("longitudinal record of ", record_to_check$wave, " with external reference: ", record_to_check$meta_external_reference))
        return(retrieve_matching_records_by_str(record_to_check$meta_external_reference))
      }
    }
  }

  retrieve_matching_records_by_qualtrics_id <- function(str_to_check) {
    match_by_qualtrics_id <- df_ids %>%
      filter(meta_response_id == str_to_check)

    if (nrow(match_by_qualtrics_id) > 1) {
      print(paste0("Found multiple matches for qualtrics ID: ", str_to_check))
      print(paste0("Trying the first match in wave: ", match_by_qualtrics_id$wave[1]))
      return(match_by_qualtrics_id[1, ] %>% classify_2020_record())
    } else if (nrow(match_by_qualtrics_id) == 1) {
      print(paste0("Found match for qualtrics ID: ", str_to_check, " in wave: ", match_by_qualtrics_id$wave))
      return(match_by_qualtrics_id %>% classify_2020_record())
    } else {
      return("invalid-no-qualtrics-id")
    }
  }



  retrieve_matching_records_by_uid <- function(str_to_check) {
    match_by_uid <- df_ids %>%
      filter(UID == str_to_check)

    if (nrow(match_by_uid) > 1) {
      print(paste0("Found multiple matches for UID: ", str_to_check))
      print(paste0("Trying the first match in wave: ", match_by_uid$wave[1]))
      return(match_by_uid[1, ] %>% classify_2020_record())
    } else if (nrow(match_by_uid) == 1) {
      print(paste0("Found match for UID: ", str_to_check, " in wave: ", match_by_uid$wave))
      return(match_by_uid %>% classify_2020_record())
    } else {
      return("invalid-no-uid")
    }
  }



  retrieve_matching_records_by_str <- function(str_to_check) {
    print(paste0("Searching for matches for: ", str_to_check))
    is_qualtrics_id <- str_to_check %>% str_detect("^R_")
    is_uid <- str_to_check %>% str_detect("^20[A-Z]L")
    is_old_uid <- str_to_check %>% str_detect("^\\d{5,6}")

    if (is_qualtrics_id) {
      return(retrieve_matching_records_by_qualtrics_id(str_to_check))
    }
    if (is_uid) {
      return(retrieve_matching_records_by_uid(str_to_check))
    }
    if (is_old_uid) {
      return(classify_2018_uid(str_to_check))
    }
  }

  for (
    row in seq_len(nrow(df_to_decode))
  ) {
    print(paste0("Row ", row, " of ", nrow(df_to_decode)))
    str_to_check <- df_to_decode[[row, "meta_external_reference"]]
    df_to_decode[row, "recoded_results"] <- retrieve_matching_records_by_str(str_to_check)
  }

  df_to_decode %>%
    write_csv("dist/data/irregular_longitudinal_recode.csv")
}

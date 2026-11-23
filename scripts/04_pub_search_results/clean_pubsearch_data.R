# This script applies corrections and prepares the data for further review of difficult cases
# 2155 completed extractions - 7 withdrawn during review - 1 extracted but non-resolving - 7 that should not have been extracted in the first place = 2140

library(readr)
library(dplyr)
library(tidyr)
library(janitor)
library(readxl)
library(rlang)
library(stringr)
library(here)
library(lubridate)


# Load data ---------------------------------------------------------------


# Read in latest cleaned version of the extractions dataset
extractions <- read_csv("results_clean_2026-04-09.csv")


# Integrate pub type corrections from MMP ---------------------------------

pubtype_corrections_mmp <- read_excel(here("data", "processed", "pub_search_cleaning", "phase_1", "iv3_resolution_pubtype_mmp_03112025.xlsx")) |>
  filter (
    !is.na(earliest_pub_type_corrected)
  ) |> 
  select(
    trial_id,
    earliest_pub_type_corrected
  ) |>
  rename(earliest_pub_type = earliest_pub_type_corrected)

# Integrate MMP corrections into the dataset
data <- extractions |>
  rows_upsert(pubtype_corrections_mmp, by = "trial_id")


# Find extraction errors --------------------------------------------------


# Add count of records and crossreg_is_subsequent_reg == "Yes" within each cluster
check_subsequent_crossreg <- data |>
  group_by(crossreg_id) |> 
  mutate(n = 1:n(),
         # Add number of crossreg per cluster
         crossreg_n = if_else(is.na(crossreg_id), 1, max(n)),
         # Add number of subsequent reg in a cluster
         n_subsequent_reg = sum(crossreg_is_subsequent_reg == "Yes", na.rm = TRUE)
  ) |> 
  ungroup() |>
  arrange(crossreg_id)

# Flag cases where `crossreg_is_subsequent_reg` was wrongly encoded and needs to be corrected
check_subsequent_crossreg <- check_subsequent_crossreg |>
  filter(
    crossreg_n == 1 & n_subsequent_reg != 0 | crossreg_n == 2 & n_subsequent_reg != 1 | crossreg_n == 3 & n_subsequent_reg != 2
  )


# Implement corrections ---------------------------------------------------

# # Log corrections needed to the 'crossreg_is_subsequent_reg` variable
# corrections_subsequent_reg <- tibble(
#   trial_id = c("NCT01614132", "NCT01717677", "NCT02653313", "NCT03339973"),
#   crossreg_is_subsequent_reg = c("No", "No", "No", "Yes"),
#   crossreg_pub_already_identified = c(NA_character_, NA_character_, NA_character_, "No")
# )
# 
# # Integrate these corrections back into the dataset
# data_corrected <- data |>
#   rows_upsert(corrections_subsequent_reg, by = "trial_id")
# 
# # Log correction requested by TB (by mistake did not acknowledge pub already found in first reg of crossreg cluster)
# corrections_additional <- tibble(
#   trial_id = "2007-007262-38",             
#   crossreg_pub_already_identified = "Yes",
#   crossreg_new_earlier_pub_found = "No, neither linked in the registration nor via the Google search",
#   is_pub_reglinked = NA_character_,
#   is_pub_google = NA_character_
# )

# # Integrate these corrections back into the dataset
# data_corrected <- data_corrected |>
#   rows_upsert(corrections_additional, by = "trial_id")
# 
# # Implement discrete corrections
# # Correct extractor name
# data_corrected$extractor[data_corrected$trial_id == "NCT02906475"] <- "Gina_MW"
# 
# # Correct PMID # VN corrects this by enforcing correct coltype
# #data_corrected$earliest_pub_pmid[data_corrected$trial_id == "DRKS00025613"] <- "36377624"
# 
# # Correct publication date # VN will fix these issues when loading the data
# #data_corrected$earliest_pub_date[data_corrected$trial_id == "DRKS00012507"] <- "1 June 2020"
# 
# # Correct DOI
# data_corrected$earliest_pub_doi[data_corrected$trial_id == "NCT00894569"] <- "10.1200/JCO.2019.37.15_suppl.4120"
# 
# # Correct DOI
# data_corrected$earliest_pub_doi[data_corrected$trial_id == "NCT02682693"] <- "10.1200/JCO.2020.38.15_suppl.580"
# 
# # Correct DOI
# data_corrected$earliest_pub_doi[data_corrected$trial_id == "DRKS00004431"] <- "10.1024/1661-4747/a000288"
# 
# # Correct registry-linked URL
# data_corrected$pub_reglinked_url[data_corrected$trial_id == "DRKS00017528"] <- "https://doi.org/10.3233/JPD-213119"
# 
# # Correct earliest pub URL
# data_corrected$earliest_pub_url[data_corrected$trial_id == "NCT01225575"] <- "https://doi.org/10.1177/0363546516646092"
# 
# # Correct earliest pub DOI
# data_corrected$earliest_pub_doi[data_corrected$trial_id == "NCT01225575"] <- "10.1177/0363546516646092"
# 
# # Remaining cases that need to be corrected
# # NCT00606723 (proxy) - VN will do this


# Add additional comments across different sources ------------------------


# Add comments from Slack, emails, trial sheets, etc.
comment_updates <- c(
  "NCT03626831" = "please check possible earlier publication https://doi.org/10.1161/circ.146.suppl_1.13958", #MW slack
  "NCT01401582" = "Please double check if I got the earliest eligible publication", #TB trial sheet
  "NCT04695964" = "WARNING Observational study, so I did not search for results", #TB trial sheet
  "NCT03236454" = "Letter to the editor - not sure if peer reviewed", #TB trial sheet
  "NCT02854319" = "REPEAT SEARCH. Many previous trials of this device so I may have missed the publication for this trial", #TB trial sheet
  "NCT01183767" = "CROSS REGISTERED. Results on EUCRT but these do NOT contain results: https://www.clinicaltrialsregister.eu/ctr-search/trial/2009-016482-28/DE", #TB trial sheet
  "NCT04698993" = "Does not seem to be an UMC study", #TB trial sheet
  "NCT02419378" = "pp from the registration are only one cohort within the CTRP. This seems to be the only CTRP reporting on the results from this cohort. Would you judge this as an eligible results publication?", # MMP slack
  "2008-005925-12" = "Withdrawn so I skipped the cross-registered NCT record", #DF trial sheet
  "NCT02077634" = "Cross-registered EUCTR record does not resolve", #GB trial sheet
  "2012-002944-25" = "No DE protocol", #validation check
  "2016-004143-36" = "No DE protocol", #validation check
  "NCT02615860" = "Abstract EACS2023: 607" #re-linking missed crossreg
)

# Add comments into final_comments provided this is empty

data_enriched <- data |>
  mutate(
    new_comment = comment_updates[trial_id],
    
    # Concatenate if existing comment is non-empty, otherwise just replace
    final_comments = case_when(
      !is.na(new_comment) & !is.na(final_comments) & final_comments != "" ~ 
        str_c(final_comments, " | ", new_comment),  # append with separator
      
      !is.na(new_comment) ~ new_comment,  # new comment only
      
      TRUE ~ final_comments  # unchanged
    )
  ) |>
  select(-new_comment)


# Add variables for manual resolution ------------------------------------------

# Note for cross-registrations: the check box responses for second review requested
# and high media interest will be considered as soon as it is checked for any
# trial ID in a cross-registration cluster

data_enriched <- data_enriched |>
  group_by(crossreg_id) |>
  mutate(
    # Only for crossreg clusters, extend the second_review_requested answer to all reg
    second_review_requested = case_when(
      !is.na(crossreg_id) & any(second_review_requested == "Yes, second review needed", na.rm = TRUE) ~ 
        "Yes, second review needed",
      TRUE ~ second_review_requested
    ),
    # Only for crossreg clusters, extend the high_media_interest answer to all reg
    high_media_interest = case_when(
      !is.na(crossreg_id) & any(high_media_interest == "Yes, this study might be of high media interest", na.rm = TRUE) ~ 
        "Yes, this study might be of high media interest",
      TRUE ~ high_media_interest
    )
  ) |>
  ungroup()

# Flag cases where no pub found
data_enriched <- data_enriched |>
  mutate(
    pub_found_single = !is.na(earliest_pub_type)
  ) |>
  group_by(crossreg_id) |>
  mutate(
    pub_found_cluster = if_else(any(pub_found_single, na.rm = TRUE), TRUE, FALSE, missing = FALSE)
  ) |>
  ungroup()

# Update as needed
pubtypes_to_check <- c("abstract",
                       "Abstracts",
                       "Abstract conference talk",
                       "Abstract poster",
                       "abstract for a poster session",
                       "Brief correspondence",
                       "brief report",
                       "clinical paper",
                       "communication",
                       "conference",
                       "Conference Abstract",
                       "Conference Abstract (P130)",
                       "Conference paper",
                       "conference presentation",
                       "Conference Proceedings",
                       "congress abstract",
                       "congress abstract published in peer reviewed journal",
                       "Correspondence",
                       "letter",
                       "letter to the editor",
                       "meeting abstract",
                       "Meeting abstracts",
                       "news",
                       "Oral presentation - abstract",
                       "poster",
                       "Poster abstract",
                       "Poster presentation",
                       "presentation",
                       "Probably conference abstract",
                       "Research correspondence",
                       "Research Letter",
                       "review",
                       "Scientific Abstract",
                       "short communication",
                       "State-of-the-Art Review",
                       "talk",
                       "unclear"
                       )

data_enriched <- data_enriched |>
  mutate(
    
    # Create flag for publication types to check
    pub_type_check_needed = if_else(
      if_any(
        earliest_pub_type,
        #c(earliest_pub_type, pub_type_openalex, pub_type_pmid),
        ~str_detect(., regex(paste0("\\b(", paste(pubtypes_to_check, collapse = "|"), ")\\b"), ignore_case = TRUE))
      ), TRUE, FALSE
    )
  )


# Prepare data for manual review ------------------------------------------


data_enriched <- data_enriched |>
  mutate(
    
    # Triage whether review is needed based on existing data and comments
    review_action_single = case_when(
      
      second_review_requested == "Yes, second review needed" ~ "Review Requested",
      earliest_pub_matches_reg == "I have a doubt" | !is.na(earliest_pub_matches_reg_comment) ~ "Review Needed",
      !is.na(crossreg_comment1) | !is.na(crossreg_comment2) | !is.na(final_comments) ~ "Check Comments",
      pub_type_check_needed ~ "Check pub type",
      TRUE ~ "No Review Needed"
      
    )
  ) |>
  group_by(crossreg_id) |>
  mutate(
    
    review_action_cluster = case_when(
      
      # If at least one row had a requested review
      !is.na(crossreg_id) & any(review_action_single == "Review Requested") ~ "Review Requested",
      # If at least one row needs review
      !is.na(crossreg_id) & any(review_action_single == "Review Needed") ~ "Review Needed",
      # If at least one row has comments to check
      !is.na(crossreg_id) & any(review_action_single == "Check Comments") ~ "Check Comments",
      # If at least one row has pub type to check
      !is.na(crossreg_id) & any(review_action_single == "Check pub type") ~ "Check pub type",
      
      TRUE ~ review_action_single  # fallback to the row-level action
    )
  ) |>
  ungroup()

data_enriched <- data_enriched |> 
  mutate(
    review_action = if_else(is.na(crossreg_id), review_action_single, review_action_cluster)
  ) |>
  select(-review_action_single, -review_action_cluster)


# Prepare review sheets ---------------------------------------------------


review_cases <- data_enriched |>
  mutate(
    review_status = NA_character_,
    reviewer = NA_character_,
    date_of_check =NA_character_,
    review_pubtype_is_eligible = NA_character_,
    review_pubtype_correction = NA_character_,
    review_has_pub = NA,
    review_earliest_doi = NA_character_,
    review_earliest_pubtype = NA_character_,
    review_earliest_pmid = NA_character_,
    review_next_best_doi = NA_character_,
    review_next_best_pubtype = NA_character_,
    review_ineligible_and_no_pub = NA_character_,
    review_comments = NA_character_
    
  ) |>
  arrange(
    factor(review_action, levels = c(
      "Review Requested", 
      "Review Needed", 
      "Check Comments", 
      "Check pub type",
      "No Review Needed")),
    crossreg_id, timestamp
  ) |>
  relocate(
    euctr_comment_withdrawn,
    crossreg_comment1,
    crossreg_comment2,
    earliest_pub_matches_reg_comment, 
    final_comments,
    .before = pub_type_check_needed
  ) |>
  relocate(
    pub_type_check_needed, .before = review_action
  ) |>
  relocate(
    timestamp, extractor, .after = registry_url
  ) |>
  relocate(
    crossreg_id, .after = trial_id
  ) |>
  mutate(
    review_pubtype_is_eligible = if_else(review_action != "Check pub type", "No check needed", review_pubtype_is_eligible),
    review_pubtype_correction = if_else(review_action != "Check pub type", "No check needed", review_pubtype_correction)
  )


# Resolution of DRKS summary results -------------------------------------------
# For all cases with summary results YES, OTHER, or UNSURE, review needed
# For all cases with summary results = YES, check or determine summary results date


# Add specific cases that TB flagged needing review in the trial sheet
extraction_tb <- read_excel(here("iv3-main-extraction", "iv3-main-extraction-tb.xlsx"))

extraction_tb_drks <- extraction_tb |>
  filter(
    registry == "DRKS",
    Extractor == "TB"
  ) |>
  rename(
    comments = ...16
  ) |>
  # join in results of the extraction
  left_join(
    data_enriched |> select(trial_id, drks_is_sumres), by = "trial_id"
  ) |>
  # Filter for those where a review was requested
  filter(
    !is.na(comments)
  )

drks_trials_review_tb <- extraction_tb_drks$trial_id

# Additional trial to check for DRKS summary results based on all remaining comments (all extractors)
supp_drks_to_check <- "DRKS00010783"


# Limit to DRKS trials where response for DRKS sumres was something other than "No" or there was a doubt (all extractors) or a review was requested by TB
review_cases_drks_sumres <- data_enriched |>
  filter(
    registry == "DRKS",
    drks_is_sumres != "No, summary results are not uploaded in the DRKS registration" | trial_id %in% drks_trials_review_tb | trial_id == supp_drks_to_check
  ) |> 
  select(
    trial_id,
    extractor,
    registry,
    registry_url,
    crossreg_id,
    drks_is_sumres,
    drks_sumres_date,
    drks_comment_sumres,
    final_comments
  ) |>
  mutate(
    review_drks_is_sumres = NA_character_,
    review_drks_sumres_date = NA_character_,
    review_comments = NA_character_
  ) |>
  relocate(review_drks_is_sumres, .after = drks_sumres_date) |>
  relocate(review_drks_sumres_date, .after = review_drks_is_sumres) |>
  relocate(review_comments, .after = review_drks_sumres_date)

################################################################################
##
## [ PROJ ] < College Data Project >
## [ FILE ] < psd_core_function_list.R >
## [ AUTH ] < Jeffrey Yo / yjeffrey77, updated 12/09/2026 aridimagiba >
##
## Renamed from psd_rfk_function_list.R.Name now reflects that this is the core, 
## shared function library for the whole PSD pipeline — expected to grow as 
## cleaning logic gets more nuanced, not scoped to any one site or script.
################################################################################

#Goal: To have a Rscript that only contains the functions used to clean and
# merge the NSC and PSD data.

#By having these functions in a separate script, it will make it easier to  
#modify these functions in the future.  

# This is better than having the functions and the code to clean 
# the PSD files as that would make a very long R script.

# EXECUTION ORDER (called by 01-merge-nsc-to-psd.R):
# clean_nsc_names() → add_student_id() → add_psd_variables() →
# merge_nsc_master() → assign_column_classes() → parse_dates() →
# check_type() / check_type_mismatch()

## -----------------------------------------------------------------------------
# FUNCTIONS IN THIS FILE:
# Part 0 - Guards/Assertions
#   assert_row_count_stable()       — stops the script if a row-preserving
#                                      transformation (e.g. a 1:1 join)
#                                      unexpectedly changed row count
#   assert_row_count_not_increased() — stops the script if a filtering join
#                                      (e.g. inner_join) unexpectedly
#                                      gained rows (drops are OK, gains
#                                      mean a duplicate join key)
#
# Part 1 - NSC Data Cleaning
#   clean_nsc_names()       — standardizes NSC column names
#   add_student_id()        — extracts and adds student ID
#   add_psd_variables()     — adds system_type, record_term, record_year
#
# Part 2 - Merging
#   merge_nsc_master()      — joins NSC data with master student list
#   assign_column_classes() — standardizes column data types
#   parse_dates()           — converts date columns to Date class
#   check_type()            — compares column types across data frames
#   check_type_mismatch()   — surfaces type mismatches before binding
#
# Part 3 - Annotation
#    flag_superseded()       — flags placeholder rows superseded by a later
#                              NSC/STAFF_VERIFIED record (annotation only;
#                              called by dedup-apply-corrections.R Part 9)
#
# Part 4 - Reference/QA
#   check_person()          — filter by first and last name
#   check_person_first()    — filter by first name
#   check_person_last()     — filter by last name
#   check_id()              — filter by student ID 
## -----------------------------------------------------------------------------
## Part 0 - Guards/Assertions
## -----------------------------------------------------------------------------

#' Assert a transformation didn't change row count
#'
#' Used after any step that should be row-preserving (e.g. a left_join
#' meant to add columns, not rows). If row count changed, that almost
#' always means a duplicate/NA join key on the right-hand table caused a
#' many-to-many fan-out — the exact bug that inflated nsc_data from 4543
#' to 5067 rows via institution_lookup and master_stu_df duplicates.
#' Fails loudly with stop() rather than letting the inflated row count
#' silently flow downstream into the merged PSD.
#'
#' @param before Row count captured immediately before the operation
#' @param df Data frame immediately after the operation
#' @param step_name Label identifying the step, used in the error message
#' @return df, invisibly, so this can be chained/wrapped around an assignment
assert_row_count_stable <- function(before, df, step_name) {
  if (nrow(df) != before) {
    stop("⚠️ Row count changed during ", step_name, ": ",
         before, " → ", nrow(df),
         ". This step should be row-preserving — check for a duplicate ",
         "or NA join key on the right-hand table before proceeding.")
  }
  invisible(df)
}

#' Assert a transformation didn't INCREASE row count
#'
#' Looser variant of assert_row_count_stable() for steps where some row
#' loss is expected/normal (e.g. an inner_join() that legitimately drops
#' unmatched records), but any row GAIN still signals a many-to-many
#' fan-out from a duplicate join key and should fail loudly.
#'
#' @param before Row count captured immediately before the operation
#' @param df Data frame immediately after the operation
#' @param step_name Label identifying the step, used in the error message
#' @return df, invisibly
assert_row_count_not_increased <- function(before, df, step_name) {
  if (nrow(df) > before) {
    stop("⚠️ Row count INCREASED during ", step_name, ": ",
         before, " → ", nrow(df),
         ". A join here should only ever drop unmatched rows, never add ",
         "extras — check for a duplicate join key on the right-hand table.")
  }
  invisible(df)
}

## -----------------------------------------------------------------------------
## Part 1 - NSC Data Cleaning
## -----------------------------------------------------------------------------

#' Standardize NSC column names to PSD naming conventions
#'
#' @param nsc_data Raw NSC StudentTracker detail CSV
#' @return nsc_data with renamed columns matching the PSD schema
# Called in 01-merge-nsc-to-psd.R, Part 1 step 1a

clean_names_nsc_data<-function(nsc_data){
  nsc_data<- clean_names(nsc_data)
  # NOTE: clean_names() from janitor handles lowercase conversion
  # tolower() is redundant here
  nsc_data <- nsc_data %>% rename(record_found = record_found_y_n,
                                  college_code = college_code_branch,
                                  cc_4year = x2_year_4_year,
                                  public_private = public_private,
                                  he_graduated = graduated, 
                                  coll_grad_date = graduation_date,
                                  hs_grad_date = high_school_grad_date,
                                  req_return_field = requester_return_field) 
  return(nsc_data)
}

#' Extract student ID from NSC's unique identifier field
#'
#' @param nsc_data Raw NSC data frame after clean_nsc_names()
#' @return nsc_data with student_id column added, sorted by grad date
# Called in 01-merge-nsc-to-psd.R, Part 1 step 2

add_student_id<-function(nsc_data){
  nsc_data <- nsc_data %>% 
    mutate(student_id = str_squish(str_remove(string = your_unique_identifier,
                                    "_.*$")))
  nsc_data <- select(nsc_data, student_id,  first_name, middle_name, last_name, name_suffix, req_return_field, record_found,
                     high_school_code, hs_grad_date, college_code, college_name, college_state, cc_4year, public_private,
                     enrollment_begin, enrollment_end, enrollment_status, he_graduated, coll_grad_date, degree_title, major, college_sequence,
                     program_code) #select df without nsc id
  nsc_data <- arrange(nsc_data,hs_grad_date,last_name,
                      first_name, middle_name, enrollment_begin)
  return(nsc_data)
}


#' Create PSD-specific variables not part of the raw NSC data
#'
#' Adds status_source, system_type, record_year, and record_term.
#' Also transforms date strings to ymd dates.
#'
#' @param nsc_data Raw NSC data frame after clean_nsc_names()
#' @param institution_lookup Institution reference table, joined by
#'   college_code to derive system_type
#' @return nsc_data with status_source, system_type, record_year, and
#'   record_term columns added, and date strings transformed to ymd dates
# Called in 01-merge-nsc-to-psd.R, Part 1 step 5

add_psd_variables<-function(nsc_data,institution_lookup){
  n_in <- nrow(nsc_data)  # captured before the join, for the row-count guard below
  
  # Fix: institution_lookup can contain a duplicate/NA college_code (e.g.
  # multiple rows with a blank code), which fans out the left_join below
  # via dplyr's NA==NA matching. Dedupe before joining rather than
  # silencing the warning with relationship="many-to-many", which hides
  # the problem instead of preventing it. Coded and non-coded (NA-code)
  # institutions are deduped separately so genuinely distinct non-coded
  # colleges (e.g. foreign institutions with no NSC code) aren't collapsed
  # into a single row and don't lose their own system_type.
  institution_lookup_coded <- institution_lookup %>%
    filter(!is.na(college_code)) %>%
    distinct(college_code, .keep_all = TRUE)
  
  institution_lookup_uncoded <- institution_lookup %>%
    filter(is.na(college_code)) %>%
    distinct(college_name, .keep_all = TRUE)
  
  nsc_data <- nsc_data %>%
    # status_source values:
    # NSC          — record confirmed by National Student Clearinghouse
    # staff        — record confirmed by school counselor
    # self-reported — student self-reported their enrollment
    # old_psd      — record from pre-2019 database before long format conversion
    # MISSING DATA — status unknown, follow-up needed
    mutate(status_source = recode(record_found, "Y" = "NSC")) %>% 
    # add grad year
    mutate(hs_grad_year=str_match(string = nsc_data$hs_grad_date, pattern = '^\\d{4}')) %>% 
    # Convert date strings to Date class 
    # NSC currently sends dates in YYYYMMDD format
    # Historical format handling (pre-2019) is managed by parse_dates()
    mutate(enrollment_begin_date = ymd(enrollment_begin),
           enrollment_end_date = ymd(enrollment_end),
           coll_grad_date_date = ymd(coll_grad_date),
           hs_grad_date_date = ymd(hs_grad_date)) %>% 
    #join institution (sys_type) attributes using college_code — coded
    #institutions match on college_code; uncoded (NA college_code)
    #institutions fall back to matching on college_name instead, so
    #distinct non-coded colleges keep their own system_type rather than
    #all collapsing onto whichever one row survived a code-only dedupe
    left_join(institution_lookup_coded %>% 
                select(college_code,system_type),
              by = "college_code") %>% 
    left_join(institution_lookup_uncoded %>%
                select(college_name, system_type_by_name = system_type),
              by = "college_name") %>%
    mutate(system_type = coalesce(system_type, system_type_by_name)) %>%
    select(-system_type_by_name) %>%
    select(student_id,first_name, middle_name, last_name, name_suffix, record_found, req_return_field, high_school_code,
           hs_grad_date_date, college_code, college_name, college_state, cc_4year, public_private,enrollment_begin_date,
           enrollment_end_date,enrollment_status, he_graduated, coll_grad_date_date,degree_title, major, college_sequence,
           program_code,status_source, system_type,hs_grad_year) %>%
    rename(hs_grad_date='hs_grad_date_date', #rename date variables
           enrollment_begin = 'enrollment_begin_date',
           enrollment_end = 'enrollment_end_date',
           coll_grad_date = 'coll_grad_date_date')
  
  # Guard: the institution_lookup join above should always be row-preserving.
  # If it isn't, a duplicate/NA college_code or college_name has crept back
  # into institution_lookup — fail loudly here instead of letting an
  # inflated nsc_data flow downstream (this is what caused the 4543 → 5067
  # row-count bug previously).
  nsc_data <- assert_row_count_stable(n_in, nsc_data, "add_psd_variables() institution join")
  
  #add record_year 
  nsc_data <- nsc_data %>%
    mutate(enrollment_year=year(enrollment_begin)) #figure out enrollment year
  nsc_data<-nsc_data  %>%
    mutate(coll_grad_year=year(coll_grad_date)) #figure out grad year 
  nsc_data <-nsc_data %>%
    mutate(record_year = if_else(is.na(enrollment_year),
                                 coll_grad_year,
                                 enrollment_year)) #combine enrollment year and grad year to create record year
  # creates psd variable record_term 
  # record_term logic:
  # enrollment_begin and enrollment_end month combinations determine record_term
  # enrollment_begin date arrives from NSC as YYYYMMDD string — converted to date above
  # UC summer exception: Aug-Sep enrollment at UC = summer (quarter system)
  # Non-UC: Aug-Sep = fall (semester system starts in August)
  # Graduation records: term derived from coll_grad_date when he_graduated == "Y"
  nsc_data <-nsc_data%>% mutate(record_term = case_when(
    month(enrollment_begin) == 8 & month(enrollment_end) == 12 ~ "fall",
    month(enrollment_begin) == 9 & month(enrollment_end) == 12 ~ "fall",
    month(enrollment_begin) == 10 & month(enrollment_end) == 12 ~ "fall",
    month(enrollment_begin) == 7 & month(enrollment_end) == 11 ~ "fall",
    month(enrollment_begin) == 8 & month(enrollment_end) == 9 & system_type == "UC" ~ "summer",
    month(enrollment_begin) == 8 & month(enrollment_end) == 9 & system_type != "UC" ~ "fall",
    month(enrollment_begin) == 8 & month(enrollment_end) == 8  ~ "fall",
    month(enrollment_begin) == 8 & month(enrollment_end) == 11  ~ "fall",
    month(enrollment_begin) == 8 & month(enrollment_end) == 10  ~ "fall",
    month(enrollment_begin) >= 9 & month(enrollment_end) <= 11  ~ "fall",
    month(enrollment_begin) >= 8 & month(enrollment_end) <= 3  ~ "winter",
    month(enrollment_begin) == 1 & month(enrollment_end) <= 4 ~ "winter",
    month(enrollment_begin) == 1 & month(enrollment_end) == 5 ~ "spring",
    month(enrollment_begin) >= 2 & month(enrollment_end) <= 5 ~ "spring",
    month(enrollment_begin) <= 4 & month(enrollment_end) == 6 ~ "spring",
    month(enrollment_begin) >= 5 & month(enrollment_end) <= 9 ~ "summer",
    month(coll_grad_date) %in% 7:9  & he_graduated  == "Y"  ~ "summer",
    month(coll_grad_date) %in% 10:12  & he_graduated  == "Y" ~ "fall",
    month(coll_grad_date) %in% 1:4  & he_graduated  == "Y" ~ "winter",
    month(coll_grad_date) %in% 5:6  & he_graduated  == "Y"  ~ "spring"))
  # Final column selection — demographics added downstream in merge_nsc_master  
  nsc_data<- select(nsc_data, student_id,first_name, middle_name, last_name, name_suffix, record_found, req_return_field, high_school_code,
                    hs_grad_date, college_code, college_name, college_state, cc_4year, public_private,enrollment_begin,
                    enrollment_end,enrollment_status, he_graduated, coll_grad_date,degree_title, major, college_sequence,
                    program_code, status_source, record_year, record_term,system_type,hs_grad_year) 
  
  return(nsc_data)
}

## -----------------------------------------------------------------------------
## Part 2 - Merging
## -----------------------------------------------------------------------------

#' Merge demographic data from the master student list into the NSC data
#'
#' @param nsc_data NSC data frame after add_psd_variables()
#' @param master_data Master student list with demographics
#' @return nsc_data with hs_grad_year, gender, race/ethnicity, poverty
#'   indicator, hs_diploma, and psd_id added
# Called in 01-merge-nsc-to-psd.R, Part 2 step 2

merge_nsc_master<-function(nsc_data, master_data){
  n_in <- nrow(nsc_data)  # captured before the join, for the row-count guard below
  
  # psd with student demos----
  merge_data<- inner_join(nsc_data, master_data,  by = "student_id") %>%
    relocate(psd_id, .after = last_col())
  
  # Guard: inner_join() here is expected to DROP unmatched rows (e.g. NSC
  # records with no master list match), so an exact row-count match isn't
  # required — but any INCREASE means a duplicate/NA student_id fan-out on
  # the master_data side, which is what caused the 4543 → 5067 bug
  # previously. Fail loudly instead of silently inflating the merge.
  merge_data <- assert_row_count_not_increased(n_in, merge_data, "merge_nsc_master()")
  
  return(merge_data)
}

#' Convert date columns to Date class for consistent analysis and merging
#'
#' Handles four date formats present in PSD history:
#' \itemize{
#'   \item YYYYMMDD — current NSC format (2019+)
#'   \item M/D/YY — old NSC format (pre-2019)
#'   \item YYYY-MM-DD — saved PSD CSV format
#'   \item M/D/YY H:MM — spreadsheet-export artifact (see note below)
#' }
#'
#' @param df Any PSD data frame with date columns (nsc_data or psd_data)
#' @return df with enrollment_begin, enrollment_end, coll_grad_date, and
#'   hs_grad_date converted to Date class
# Called in 01-merge-nsc-to-psd.R, Part 3 step 3b and Part 4 step 3
#
# NOTE on the "M/D/YY H:MM" format: some historical rows carry a trailing
# time component (e.g., "6/9/22 7:52") that is NOT a real recorded time —
# confirmed by the same exact time appearing across records from entirely
# different years/cohorts (2020, 2022, 2023 all showing "7:52"), which
# rules out a genuine per-record timestamp. Most likely a spreadsheet
# export artifact (Excel/Box stamping a date-only column with the file's
# save/open time when it gets reformatted as datetime). as.Date() safely
# discards the time component once parsed — these fields are inherently
# date-only concepts (a graduation date has no meaningful time-of-day),
# so dropping it is correct, not just convenient.

parse_dates <- function(df) {
  df %>%
    mutate(
      enrollment_begin = as.Date(parse_date_time(enrollment_begin, 
                                                 orders = c("Ymd", "mdy", "ymd", "mdy HM"))),
      enrollment_end   = as.Date(parse_date_time(enrollment_end,   
                                                 orders = c("Ymd", "mdy", "ymd", "mdy HM"))),
      coll_grad_date   = as.Date(parse_date_time(coll_grad_date,   
                                                 orders = c("Ymd", "mdy", "ymd", "mdy HM"))),
      hs_grad_date     = as.Date(parse_date_time(hs_grad_date,     
                                                 orders = c("Ymd", "mdy", "ymd", "mdy HM")))
    )
}

#' Assign correct data types to all non-date PSD columns
#'
#' Standardizes text columns to uppercase for consistent filtering and
#' reporting. The notes column is excluded from uppercase conversion since
#' it contains free-text staff input.
#'
#' @param df Any PSD data frame (nsc_data or psd_data)
#' @return df with correct column classes and uppercase text columns
# Called in 01-merge-nsc-to-psd.R, Part 3 step 3a and Part 4 step 3

# COLUMN CLASS REFERENCE
# Column              Source    Class       toupper()   Rationale
# -------             ------    -------     ---------   ---------
# student_id          PSD       character   NO          Case-sensitive ID — changing case breaks joins
# first_name          NSC       character   YES         Standardize for reporting
# middle_name         NSC       character   YES         Standardize for reporting
# last_name           NSC       character   YES         Standardize for reporting
# name_suffix         NSC       character   YES         Standardize for reporting
# record_found        NSC       character   YES         NSC flag value — standardize
# req_return_field    NSC       character   YES         NSC return field — standardize
# high_school_code    NSC       character   YES         Code stored as string not number
# college_code        NSC       character   NO          Federal school code — case matters for joins
# college_name        NSC       character   YES         Standardize for filtering and reporting
# college_state       NSC       character   YES         Standardize for filtering
# cc_4year            NSC       character   YES         Controlled vocabulary — standardize
# public_private      NSC       character   YES         Controlled vocabulary — standardize
# enrollment_begin    NSC       date        NO          Parsed by parse_dates()
# enrollment_end      NSC       date        NO          Parsed by parse_dates()
# enrollment_status   NSC       character   YES         NSC status value — standardize
# he_graduated        NSC       character   YES         NSC flag value — standardize
# coll_grad_date      NSC       date        NO          Parsed by parse_dates()
# degree_title        NSC       character   YES         Standardize for reporting
# major               NSC       character   YES         Standardize for reporting
# college_sequence    NSC       numeric     NO          Numeric sequence — toupper() not applicable
# program_code        NSC       character   YES         Standardize for reporting
# hs_grad_date        NSC       date        NO          Parsed by parse_dates()
# status_source       PSD       character   YES         Controlled vocabulary — standardize
# record_year         PSD       integer     NO          Derived from enrollment_begin — year as integer
# record_term         PSD       character   YES         Derived from enrollment_begin/end months
# system_type         PSD       character   YES         Joined from institution_lookup via college_code
# hs_grad_year        PSD       integer     NO          Derived from hs_grad_date — year as integer
# gender              MASTER    character   YES         Controlled vocabulary — standardize
# race_ethnicity      MASTER    character   YES         Controlled vocabulary — standardize
# poverty_indicator   MASTER    character   YES         Controlled vocabulary — standardize
# hs_diploma          MASTER    character   YES         Controlled vocabulary — standardize
# notes               MASTER    character   NO          Staff free text — preserve original formatting
# psd_id              PSD       character   NO          Case-sensitive ID — changing case breaks joins

assign_column_classes <- function(psd_data){
  psd_data <- psd_data %>% 
    mutate(
      student_id = as.character(student_id),
      first_name = toupper(as.character(first_name)),
      middle_name = toupper(as.character(middle_name)),
      last_name = toupper(as.character(last_name)),
      name_suffix = toupper(as.character(name_suffix)),
      record_found = toupper(as.character(record_found)),
      req_return_field = toupper(as.character(req_return_field)),
      high_school_code = toupper(as.character(high_school_code)),
      college_code = as.character(college_code),
      college_name = toupper(as.character(college_name)),
      college_state = toupper(as.character(college_state)),
      cc_4year = toupper(as.character(cc_4year)),
      public_private = toupper(as.character(public_private)),
      enrollment_status = toupper(as.character(enrollment_status)),
      he_graduated = toupper(as.character(he_graduated)),
      degree_title = toupper(as.character(degree_title)),
      major = toupper(as.character(major)),
      college_sequence = as.numeric(college_sequence),
      program_code = toupper(as.character(program_code)),
      status_source = toupper(as.character(status_source)),
      record_year = as.integer(record_year),
      record_term = toupper(as.character(record_term)),
      system_type = toupper(as.character(system_type)),
      hs_grad_year = as.integer(hs_grad_year),
      gender = toupper(as.character(gender)),
      race_ethnicity = toupper(as.character(race_ethnicity)),
      poverty_indicator = toupper(as.character(poverty_indicator)),
      hs_diploma = toupper(as.character(hs_diploma)),
      notes = as.character(notes),
      psd_id = as.character(psd_id)
    )
  
  return(psd_data)
}


#' Compare column classes across multiple data frames
#'
#' Verifies consistency before binding. Returns a table showing the class
#' of each column in each data frame.
#'
#' @param df_list List of data frames to compare
#' @param df_names Optional character vector of names for each data frame
#' @return Data frame with a "column" column, and one additional column per
#'   input data frame showing the class of each variable
# Called in 01-merge-nsc-to-psd.R, Part 5 step 3b
check_type <- function(df_list, df_names = NULL) {
  
  # Assign names if not provided
  if (is.null(df_names)) {
    df_names <- paste0("df", seq_along(df_list))
  }
  
  # Get all columns across all dfs
  cols <- Reduce(union, lapply(df_list, names))
  
  # Helper function
  get_class <- function(df, col) {
    if (col %in% names(df)) {
      class(df[[col]])[1]
    } else {
      NA
    }
  }
  
  # Build result
  result <- data.frame(column = cols, stringsAsFactors = FALSE)
  
  for (i in seq_along(df_list)) {
    result[[df_names[i]]] <- sapply(cols, function(x) get_class(df_list[[i]], x))
  }
  
  return(result)
}

#' Filter check_type() output to only mismatched columns
#'
#' Returns an empty data frame if all column classes match — confirms the
#' data frames are ready to bind.
#'
#' @param df_list List of data frames to compare
#' @param df_names Optional character vector of names for each data frame
#' @return Data frame showing only mismatched columns and their classes.
#'   0 rows if no mismatches found.
# Called in 01-merge-nsc-to-psd.R, Part 5 step 3b
check_type_mismatch <- function(df_list, df_names = NULL) {
  tbl <- check_type(df_list, df_names)
  
  tbl %>%
    dplyr::filter(
      apply(tbl[-1], 1, function(x) length(unique(na.omit(x))) > 1)
    )
}

## -----------------------------------------------------------------------------
## Part 3 - Annotation
## -----------------------------------------------------------------------------

#' Flag placeholder rows superseded by a later authoritative record
#'
#' Annotation only: adds superseded_by_later_record (TRUE/FALSE). No rows are
#' added or removed. Supports reporting accuracy (e.g. completion rates), so a
#' placeholder resolved by a later authoritative record doesn't keep counting
#' as "still missing," while staying in the data as a historical record.
#'
#' Run it on a FINAL, corrected PSD (after dedup collapse, contamination fixes
#' and targeted removals). On a contaminated row set it can match a
#' placeholder to another student's record. See dedup-investigation-log.md
#' [2026-08-27], and the 2026-09-03 move of this logic to the end of
#' dedup-apply-corrections.R. Moved here from that script's Part 9 on
#' 2026-12-09 so the outcomes work can reuse it.
#'
#' Rules (confirmed 08/27/2026):
#'   - Can be flagged: any row whose status_source is NOT a superseding source
#'     (STAFF, SELF-REPORTED, INFERRED, OLD_PSD, MISSING DATA).
#'   - Can supersede: only status_source in superseding_sources (default NSC,
#'     STAFF_VERIFIED). Plain historical "STAFF" is not treated as authoritative.
#'   - Rule 1 (specific term, e.g. fall): superseded if an authoritative record
#'     exists for the same psd_id + record_term + record_year.
#'   - Rule 2 (hedge term "enrolled anytime after fall"): superseded if an
#'     authoritative record exists for the same psd_id + record_year in any of
#'     winter/spring/summer. NSC never uses the hedge term itself.
#'   - Known gap (log 2026-08-29): neither rule checks "has this student
#'     already graduated," so post-graduation placeholders aren't flagged.
#'
#' @param psd Corrected PSD data frame
#' @param superseding_sources status_source values that count as authoritative
#' @param hedge_term record_term used when the exact term is unknown
#' @param specific_terms_after_fall terms that resolve the hedge term
#' @return psd with superseded_by_later_record added (replaced if already present)
# Called in dedup-apply-corrections.R, Part 9
flag_superseded <- function(psd,
                            superseding_sources = c("NSC", "STAFF_VERIFIED"),
                            hedge_term = "enrolled anytime after fall",
                            specific_terms_after_fall = c("winter", "spring", "summer")) {
  # Drop any existing flag so re-running doesn't produce .x/.y columns
  psd <- psd %>% select(-any_of("superseded_by_later_record"))
  n_in <- nrow(psd)
  
  authoritative_records <- psd %>%
    filter(status_source %in% superseding_sources) %>%
    mutate(record_term_lower = tolower(record_term)) %>%
    distinct(psd_id, record_term_lower, record_year)
  
  rule1_superseded <- psd %>%
    filter(!status_source %in% superseding_sources,
           tolower(record_term) != hedge_term) %>%
    mutate(record_term_lower = tolower(record_term)) %>%
    semi_join(authoritative_records, by = c("psd_id", "record_term_lower", "record_year")) %>%
    distinct(psd_id, record_term, record_year)
  
  authoritative_specific_terms <- authoritative_records %>%
    filter(record_term_lower %in% specific_terms_after_fall) %>%
    distinct(psd_id, record_year)
  
  rule2_superseded <- psd %>%
    filter(!status_source %in% superseding_sources,
           tolower(record_term) == hedge_term) %>%
    semi_join(authoritative_specific_terms, by = c("psd_id", "record_year")) %>%
    distinct(psd_id, record_term, record_year)
  
  superseded_lookup <- bind_rows(rule1_superseded, rule2_superseded) %>%
    distinct() %>%
    mutate(superseded_by_later_record = TRUE)
  
  # The join key also matches the authoritative row doing the superseding, so
  # the status_source condition keeps that row from being flagged itself.
  psd <- psd %>%
    left_join(superseded_lookup, by = c("psd_id", "record_term", "record_year")) %>%
    mutate(superseded_by_later_record = coalesce(superseded_by_later_record, FALSE) &
             !status_source %in% superseding_sources)
  
  # Guard: annotation must never change the row count
  assert_row_count_stable(n_in, psd, "flag_superseded() join")
  
  # Guard: an authoritative row must never be flagged
  n_authoritative_flagged <- sum(psd$superseded_by_later_record &
                                   psd$status_source %in% superseding_sources)
  if (n_authoritative_flagged > 0) {
    stop(n_authoritative_flagged, " authoritative-source row(s) incorrectly flagged ",
         "as superseded — investigate flag_superseded() before continuing.")
  }
  
  psd
}

## -----------------------------------------------------------------------------
## Part 4 - Reference Functions
## -----------------------------------------------------------------------------
# NOTE: These are interactive QA tools for ad hoc investigation
# They are NOT called by any pipeline script
# Consider moving to psd_qa_tools.R in next cleanup pass (not
# psd_rfk_qa_tools.R — same site-agnostic naming reasoning as this file's
# own rename from psd_rfk_function_list.R to psd_core_function_list.R)
# Usage examples:
# check_id(current_psd, "2024AFLB74")
# check_person(current_psd, "MARIA", "GARCIA")
# check_person_last(current_psd, "GARCIA")

#' Filter a data frame by a person's first and last name
#'
#' @param data Data frame to filter
#' @param firstname First name to match
#' @param lastname Last name to match
#' @return data filtered to rows matching both first_name and last_name
check_person <- function(data, firstname, lastname){
  data %>% 
    filter((first_name == firstname) & (last_name == lastname))
}

#' Filter a data frame by a person's first name
#'
#' @param data Data frame to filter
#' @param firstname First name to match
#' @return data filtered to rows matching first_name
check_person_first <- function(data, firstname){
  data %>% 
    filter(first_name == firstname)
}

#' Filter a data frame by a person's last name
#'
#' @param data Data frame to filter
#' @param lastname Last name to match
#' @return data filtered to rows matching last_name
check_person_last <- function(data, lastname){
  data %>% 
    filter(last_name == lastname)
}

#' Filter a data frame by student ID
#'
#' @param data Data frame to filter
#' @param stu_id Student ID to match
#' @return data filtered to rows matching student_id
check_id <- function(data, stu_id){
  data %>% 
    filter(student_id == stu_id)
}
## -----------------------------------------------------------------------------
## END SCRIPT
## -----------------------------------------------------------------------------

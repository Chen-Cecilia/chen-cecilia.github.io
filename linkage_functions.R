## Functions copied unchanged from Karl Ho, record_linkage_workshop.R (EPPS 6302)
if (!exists("log_info")) log_info <- function(...) invisible(NULL)
# Create Texas Government Employee Data (TRS - Teacher Retirement System)
create_trs_data <- function(n = 500) {
  
  first_names <- c("John", "Maria", "Robert", "Jennifer", "Michael", "Sarah",
                   "David", "Patricia", "James", "Linda", "Daniel", "Barbara")
  last_names <- c("Smith", "Johnson", "Williams", "Brown", "Jones", "Garcia",
                  "Miller", "Davis", "Rodriguez", "Martinez", "Hernandez", "Lopez")
  
  trs <- tibble(
    record_id = paste0("TRS_", 1:n),
    first_name = sample(first_names, n, replace = TRUE),
    last_name = sample(last_names, n, replace = TRUE),
    dob = sample(seq(as.Date("1950-01-01"), as.Date("1985-12-31"), by = "day"), n),
    years_service = sample(5:40, n, replace = TRUE),
    salary_group = sample(c("Elementary", "Secondary", "Administration"), n, replace = TRUE),
    retirement_date = NA_Date_
  ) %>%
    mutate(
      # Some retirements for older employees
      retirement_date = case_when(
        years_service > 30 ~ as.Date(paste0(2020 + sample(0:4, n, replace = TRUE), 
                                              "-", 
                                              sample(1:12, n, replace = TRUE, prob = rep(1/12, 12)),
                                              "-01")),
        TRUE ~ NA_Date_
      )
    )
  
  return(trs)
}

# Create Education Agency Data (TEA - Texas Education Agency)
create_tea_data <- function(trs, n = 500, num_matches = 100, corruption_rate = 0.2) {
  
  first_names <- c("John", "Maria", "Robert", "Jennifer", "Michael", "Sarah",
                   "David", "Patricia", "James", "Linda", "Daniel", "Barbara",
                   "Jon", "Mary", "Rob", "Jen", "Mike", "Sara")  # Include variations
  last_names <- c("Smith", "Smithe", "Smyth", "Johnson", "Jonson", "Williams", 
                  "Brown", "Jones", "Garcia", "Miller", "Davis", "Rodriguez", 
                  "Martinez", "Hernandez", "Lopez", "Sanchez")
  
  tea <- tibble(
    record_id = paste0("TEA_", 1:n),
    first_name = sample(first_names, n, replace = TRUE),
    last_name = sample(last_names, n, replace = TRUE),
    dob = sample(seq(as.Date("1950-01-01"), as.Date("1985-12-31"), by = "day"), n),
    certification = sample(c("Science", "Math", "English", "Social Studies", "Special Ed"), n, replace = TRUE),
    school_district = sample(paste0("District_", 1:50), n, replace = TRUE),
    hire_date = sample(seq(as.Date("1990-01-01"), as.Date("2020-12-31"), by = "day"), n)
  )
  
  # Make the first num_matches TEA records true matches of TRS_1..TRS_num_matches.
  # The remaining TEA records are unrelated people (true non-matches).
  tea$first_name[1:num_matches] <- trs$first_name[1:num_matches]
  tea$last_name[1:num_matches] <- trs$last_name[1:num_matches]
  tea$dob[1:num_matches] <- trs$dob[1:num_matches]

  # Introduce data quality issues in the matched records only
  # About 20% of matched records have corruption or variation
  corruption_indices <- sample(1:num_matches, size = round(num_matches * corruption_rate), replace = FALSE)
  
  for (idx in corruption_indices) {
    flip <- sample(1:3, 1)
    
    if (flip == 1) {
      # Introduce name variation
      tea$first_name[idx] <- abbreviate(tea$first_name[idx], minlength = 3)
    } else if (flip == 2) {
      # Introduce small typo in last name
      last_chars <- nchar(tea$last_name[idx])
      if (last_chars > 1) {
        typo_pos <- sample(1:last_chars, 1)
        wrong_char <- sample(letters[!(letters %in% unlist(strsplit(tea$last_name[idx], "")))], 1)
        tea$last_name[idx] <- paste0(
          substr(tea$last_name[idx], 1, typo_pos - 1),
          wrong_char,
          substr(tea$last_name[idx], typo_pos + 1, last_chars)
        )
      }
    } else {
      # Shift DOB slightly (data entry error)
      tea$dob[idx] <- tea$dob[idx] + sample(c(-1, 1), 1)
    }
  }
  
  return(tea)
}

# Create a subset of KNOWN matches for validation
create_validation_set <- function(trs, tea, num_matches = 100) {
  
  # Take first 100 records from TRS
  trs_subset <- trs %>% slice(1:num_matches)
  
  # These are the "true" matches in TEA
  true_matches <- tea %>%
    slice(1:num_matches) %>%
    rename_with(~paste0("tea_", .), everything()) %>%
    rename(tea_record_id = tea_record_id)
  
  # Create ground truth
  validation <- tibble(
    trs_record_id = trs_subset$record_id,
    tea_record_id = true_matches$tea_record_id,
    is_match = TRUE
  )
  
  return(validation)
}
standardize_names <- function(name) {
  name %>%
    tolower() %>%              # Convert to lowercase
    str_trim() %>%             # Remove leading/trailing whitespace
    str_squish() %>%           # Remove extra internal whitespace
    str_replace_all("[^a-z ]", "")  # Remove punctuation/special characters
}

standardize_date <- function(date_col) {
  as.Date(date_col)
}
deterministic_linkage <- function(data_a, data_b, 
                                  id_col_a = "record_id", 
                                  id_col_b = "record_id") {
  
  log_info("Starting deterministic linkage...")
  
  matches <- tibble()
  remaining_a <- data_a
  remaining_b <- data_b
  
  # RULE 1: Exact match on last name + first name + DOB
  # (Highest confidence)
  log_info("Applying Rule 1: Last name + First name + DOB")
  
  rule1 <- remaining_a %>%
    inner_join(
      remaining_b,
      by = c("last_name_std" = "last_name_std",
             "first_name_std" = "first_name_std",
             "dob_std" = "dob_std"),
      suffix = c("_a", "_b")
    ) %>%
    mutate(
      rule_applied = "Rule_1_FullName_DOB",
      confidence = 0.99
    ) %>%
    select(!!sym(paste0(id_col_a, "_a")), 
           !!sym(paste0(id_col_b, "_b")), 
           rule_applied, confidence)
  
  matches <- bind_rows(matches, rule1)
  
  # Remove matched records
  # Matched IDs come back as record_id_a / record_id_b (from the suffixes)
  remaining_a <- anti_join(remaining_a, rule1, by = setNames("record_id_a", id_col_a))
  remaining_b <- anti_join(remaining_b, rule1, by = setNames("record_id_b", id_col_b))
  
  log_info(paste("Rule 1 found", nrow(rule1), "matches"))
  
  # RULE 2: Last name + Last name initial + DOB
  # (For records where first name varies slightly)
  log_info("Applying Rule 2: Last name + First initial + DOB")
  
  rule2 <- remaining_a %>%
    inner_join(
      remaining_b,
      by = c("last_name_std" = "last_name_std",
             "first_initial" = "first_initial",
             "dob_std" = "dob_std"),
      suffix = c("_a", "_b")
    ) %>%
    mutate(
      rule_applied = "Rule_2_LastName_Initial_DOB",
      confidence = 0.95
    ) %>%
    select(record_id_a, record_id_b, rule_applied, confidence)

  matches <- bind_rows(matches, rule2)
  remaining_a <- anti_join(remaining_a, rule2, by = setNames("record_id_a", id_col_a))
  remaining_b <- anti_join(remaining_b, rule2, by = setNames("record_id_b", id_col_b))
  
  log_info(paste("Rule 2 found", nrow(rule2), "matches"))
  
  # RULE 3: Last name + First name + DOB within 1 day
  # (For data entry errors on DOB)
  log_info("Applying Rule 3: Last name + First name + DOB (±1 day)")
  
  rule3 <- remaining_a %>%
    cross_join(remaining_b, suffix = c("_a", "_b")) %>%
    filter(
      last_name_std_a == last_name_std_b,
      first_name_std_a == first_name_std_b,
      abs(as.numeric(difftime(dob_std_a, dob_std_b, units = "days"))) <= 1
    ) %>%
    select(record_id_a, record_id_b) %>%
    mutate(
      rule_applied = "Rule_3_DOBFlex",
      confidence = 0.90
    )

  if (nrow(rule3) > 0) {
    # Remove duplicates (keep first match only)
    rule3 <- rule3 %>% distinct(record_id_a, .keep_all = TRUE)
    matches <- bind_rows(matches, rule3)
    remaining_a <- anti_join(remaining_a, rule3, by = setNames("record_id_a", id_col_a))
    remaining_b <- anti_join(remaining_b, rule3, by = setNames("record_id_b", id_col_b))
  }
  
  log_info(paste("Rule 3 found", nrow(rule3), "matches"))
  
  result <- list(
    matches = matches,
    remaining_a = remaining_a,
    remaining_b = remaining_b,
    summary = tibble(
      Rule = c("Rule 1", "Rule 2", "Rule 3"),
      Matches = c(nrow(rule1), nrow(rule2), nrow(rule3))
    )
  )
  
  return(result)
}

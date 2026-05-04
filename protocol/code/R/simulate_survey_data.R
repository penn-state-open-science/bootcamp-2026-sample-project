simulate_survey_data <- function(sub_id = "001",
                                 visit_id = 1,
                                 save_path = "data/raw_data/by_participant",
                                 measure_name = "survey",
                                 save_data = FALSE) {
  gender <- sample(c("male", "female"), 1)
  age_yrs <- sample(runif(1, 18, 35), 1)
  state <- sample(state.abb, 1)
  
  # Define the range
  start_date <- as.Date("2023-01-01")
  end_date <- as.Date("2026-05-01")
  # Create a sequence of all days in that range
  all_dates <- seq(from = start_date, to = end_date, by = "day")
  # Pick 10 random dates from the sequence
  test_date <- sample(all_dates, size = 1)
  
  height <- sample(rnorm(10, mean = 1.7, sd = 0.3), 1)
  
  df <- tibble::tibble(
    id = sub_id,
    test_date = test_date,
    gender = gender,
    age_yrs = age_yrs,
    height = height,
    state = state
  )
  
  if (save_data) {
    fn <- paste0("participant-", sub_id, "_visit-", visit_id, ".csv")
    assertthat::is.string(fn)
    
    sub_path <- file.path(save_path, paste0("participant_", sub_id))
    if (!dir.exists(sub_path)) {
      dir.create(sub_path)
      dir.create(file.path(sub_path, measure_name))
    }
    fn_full <- file.path(sub_path, measure_name, fn)
    readr::write_csv(df, fn_full)
    fn_full
  } else {
    df
  }
}
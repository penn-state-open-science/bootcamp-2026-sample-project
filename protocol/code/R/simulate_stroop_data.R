simulate_stroop_data <- function(sub_id = "001",
                                 visit_id = 1,
                                 save_path = "data/raw_data/by_participant",
                                 measure_name = "stroop",
                                 n_trials = 200,
                                 color_cond = c("red", "green", "blue", "yellow"),
                                 incong_eff_ms = 50,
                                 p_incong = .2,
                                 save_data = FALSE) {

  trial <- 1:n_trials
  
  color <- sample(rep(color_cond, n_trials/length(color_cond)),
                  size = n_trials, replace = FALSE)
  
  congruent <- sample(c(rep("cong", n_trials * (1-p_incong)), 
                        rep("incong", n_trials*p_incong)), size = n_trials, 
                      replace = FALSE)
  
  rt <- rnorm(n_trials, mean = 350, sd = 25)
  
  incong_trials <- congruent == "incong"
  rt[incong_trials] <- rt[incong_trials] + incong_eff_ms
  
  df <- tibble::tibble(
    id = sub_id,
    trial = trial,
    color = color,
    congruent = congruent,
    rt = rt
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
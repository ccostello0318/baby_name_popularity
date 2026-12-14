library(tidyverse)

analyze_name_survival <- function(
    top_n = 200,
    data_dir = "data/",
    cutoff_year = 2010,
    first_year = 1900,
    period_width = 30,
    validate = TRUE,
    show_plots = TRUE
) {
  
  # --------------------------------------------------
  # 1. Load and prepare data
  # --------------------------------------------------
  
  baby_names_list <- collect_baby_names(dir = data_dir)
  
  baby_names <- combine_baby_names(baby_names_list) |>
    rank_baby_names() |>
    is_of_top_rank(rank = top_n)
  
  survival_data <- create_survival_data(baby_names) |>
    mutate(
      sex = factor(sex, levels = c("F", "M")),
      name_id = interaction(name, sex, drop = TRUE)
    ) |>
    filter(
      !is.na(start_year),
      !is.na(duration),
      !is.na(event)
    )
  
  # --------------------------------------------------
  # 2. Group names into historical periods
  # --------------------------------------------------
  
  min_period <- floor(min(survival_data$start_year) / period_width) *
    period_width
  
  max_period <- (floor(max(survival_data$start_year) / period_width) + 1) *
    period_width
  
  period_breaks <- seq(
    min_period,
    max_period,
    by = period_width
  )
  
  period_labels <- paste0(
    period_breaks[-length(period_breaks)],
    "-",
    period_breaks[-1] - 1
  )
  
  survival_data <- survival_data |>
    mutate(
      entry_period = cut(
        start_year,
        breaks = period_breaks,
        labels = period_labels,
        right = FALSE
      ),
      entry_decade = (start_year - 1880) / 10,
      male = as.integer(sex == "M")
    )
  
  # --------------------------------------------------
  # 3. Descriptive summaries
  # --------------------------------------------------
  
  gender_summary <- survival_data |>
    group_by(sex) |>
    summarise(
      total_spells = n(),
      unique_names = n_distinct(name_id),
      mean_duration = mean(duration),
      median_duration = median(duration),
      max_duration = max(duration),
      events = sum(event == 1),
      censored = sum(event == 0),
      .groups = "drop"
    )
  
  period_summary <- survival_data |>
    group_by(entry_period) |>
    summarise(
      total_spells = n(),
      unique_names = n_distinct(name_id),
      mean_duration = mean(duration),
      median_duration = median(duration),
      events = sum(event == 1),
      censored = sum(event == 0),
      .groups = "drop"
    )
  
  # --------------------------------------------------
  # 4. Kaplan-Meier: Gender
  # --------------------------------------------------
  
  km_gender <- survfit(
    Surv(duration, event) ~ sex,
    data = survival_data
  )
  
  gender_plot <- ggsurvplot(
    km_gender,
    data = survival_data,
    conf.int = TRUE,
    pval = TRUE,
    risk.table = TRUE,
    xlab = "Years in Top Names",
    ylab = "Probability of Remaining Popular",
    title = paste("Popularity Longevity by Gender (Top", top_n, ")"),
    legend.title = "Gender",
    legend.labs = c("Female", "Male"),
    palette = c("#E76F91", "#457B9D"),
    ggtheme = theme_minimal()
  )
  
  # --------------------------------------------------
  # 5. Kaplan-Meier: Historical periods
  # --------------------------------------------------
  
  km_period <- survfit(
    Surv(duration, event) ~ entry_period,
    data = survival_data
  )
  
  period_plot <- ggsurvplot(
    km_period,
    data = survival_data,
    conf.int = FALSE,
    pval = TRUE,
    risk.table = FALSE,
    xlab = "Years in Top Names",
    ylab = "Probability of Remaining Popular",
    title = paste("Popularity Longevity by Entry Period (Top", top_n, ")"),
    legend.title = "Entry Period",
    ggtheme = theme_minimal()
  )
  
  # --------------------------------------------------
  # 6. Cox regression models
  # --------------------------------------------------
  
  cox_gender <- coxph(
    Surv(duration, event) ~ sex + cluster(name_id),
    data = survival_data
  )
  
  cox_period <- coxph(
    Surv(duration, event) ~ entry_period + cluster(name_id),
    data = survival_data
  )
  
  cox_interaction <- coxph(
    Surv(duration, event) ~
      sex * entry_decade +
      cluster(name_id),
    data = survival_data
  )
  
  # Separate non-clustered fits for PH diagnostics
  
  ph_gender <- cox.zph(
    coxph(
      Surv(duration, event) ~ sex,
      data = survival_data
    )
  )
  
  ph_period <- cox.zph(
    coxph(
      Surv(duration, event) ~ entry_period,
      data = survival_data
    )
  )
  
  ph_interaction <- cox.zph(
    coxph(
      Surv(duration, event) ~ sex * entry_decade,
      data = survival_data
    )
  )
  
  # --------------------------------------------------
  # 7. Temporal validation
  # --------------------------------------------------
  
  validation_results <- NULL
  validation_models <- NULL
  
  if (validate) {
    
    # ----------------------------------------------
    # 7a. Reconstruct historical data as of cutoff
    # ----------------------------------------------
    
    baby_names_list_old <- collect_baby_names(
      dir = data_dir,
      years = 1880:(cutoff_year - 1)
    )
    
    baby_names_old <- combine_baby_names(baby_names_list_old) |>
      rank_baby_names() |>
      is_of_top_rank(rank = top_n)
    
    survival_data_train <- create_survival_data(baby_names_old) |>
      mutate(
        sex = factor(sex, levels = c("F", "M")),
        name_id = interaction(name, sex, drop = TRUE)
      ) |>
      filter(
        !is.na(start_year),
        !is.na(duration),
        !is.na(event),
        start_year >= first_year
      ) |>
      mutate(
        entry_period = cut(
          start_year,
          breaks = period_breaks,
          labels = period_labels,
          right = FALSE
        ),
        entry_decade = (start_year - 1880) / 10,
        male = as.integer(sex == "M")
      )
    
    # ----------------------------------------------
    # 7b. Identify names censored at the cutoff
    # ----------------------------------------------
    
    censored_names <- survival_data_train |>
      filter(
        event == 0,
        end_year == cutoff_year - 1
      ) |>
      distinct(name_id)
    
    # ----------------------------------------------
    # 7c. Construct test data
    # ----------------------------------------------
    
    survival_data_test <- survival_data |>
      filter(
        # New popularity spells
        start_year >= cutoff_year |
          
          # Popularity spells continuing through
          # the final training year
          (
            name_id %in% censored_names$name_id &
              start_year < cutoff_year &
              end_year >= cutoff_year - 1
          )
      ) |>
      mutate(
        # Time already spent popular when entering
        # the test risk set
        entry_time = pmax(
          0,
          cutoff_year - start_year
        ),
        
        # Total time from original popularity entry
        exit_time = duration,
        
        # Record exits during the first test interval
        exit_time = if_else(
          start_year < cutoff_year &
            end_year == cutoff_year - 1 &
            event == 1,
          entry_time + 1,
          exit_time
        ),
        
        event_test = event,
        
        entry_decade = (start_year - 1880) / 10,
        male = as.integer(sex == "M")
      ) |>
      filter(exit_time > entry_time)
    
    # ----------------------------------------------
    # 7d. Fit models using historical data only
    # ----------------------------------------------
    
    validation_sex <- coxph(
      Surv(duration, event) ~
        sex +
        cluster(name_id),
      data = survival_data_train
    )
    
    validation_interaction <- coxph(
      Surv(duration, event) ~
        sex * entry_decade +
        cluster(name_id),
      data = survival_data_train
    )
    
    validation_spell <- coxph(
      Surv(duration, event) ~
        sex * spell +
        cluster(name_id),
      data = survival_data_train
    )
    
    # ----------------------------------------------
    # 7e. Evaluate on the test data
    # ----------------------------------------------
    
    test_predictions_sex <- predict(
      validation_sex,
      newdata = survival_data_test,
      type = "lp"
    )
    
    test_predictions_interaction <- predict(
      validation_interaction,
      newdata = survival_data_test,
      type = "lp"
    )
    
    test_predictions_spell <- predict(
      validation_spell,
      newdata = survival_data_test,
      type = "lp"
    )
    
    validation_results <- tibble(
      model = c(
        "Sex",
        "Sex * Entry Decade",
        "Sex * Spell"
      ),
      
      train_concordance = c(
        concordance(validation_sex)$concordance,
        concordance(validation_interaction)$concordance,
        concordance(validation_spell)$concordance
      ),
      
      test_concordance = c(
        concordance(
          Surv(entry_time, exit_time, event_test) ~
            test_predictions_sex,
          data = survival_data_test
        )$concordance,
        
        concordance(
          Surv(entry_time, exit_time, event_test) ~
            test_predictions_interaction,
          data = survival_data_test
        )$concordance,
        
        concordance(
          Surv(entry_time, exit_time, event_test) ~
            test_predictions_spell,
          data = survival_data_test
        )$concordance
      )
    )
    
    # ----------------------------------------------
    # 7f. Save validation objects
    # ----------------------------------------------
    
    validation_models <- list(
      train = survival_data_train,
      test = survival_data_test,
      censored_names = censored_names,
      sex = validation_sex,
      interaction = validation_interaction,
      spell = validation_spell,
      predictions = list(
        sex = test_predictions_sex,
        interaction = test_predictions_interaction,
        spell = test_predictions_spell
      )
    )
  }
  
  # --------------------------------------------------
  # 8. Display results
  # --------------------------------------------------
  
  if (show_plots) {
    
    print(gender_plot)
    print(period_plot)
    
    print(ggcoxzph(ph_gender))
    print(ggcoxzph(ph_period))
    print(ggcoxzph(ph_interaction))
    
  }
  
  # --------------------------------------------------
  # 9. Return everything
  # --------------------------------------------------
  
  results <- list(
    data = survival_data,
    
    summaries = list(
      gender = gender_summary,
      period = period_summary
    ),
    
    plots = list(
      gender = gender_plot,
      period = period_plot
    ),
    
    kaplan_meier = list(
      gender = km_gender,
      period = km_period
    ),
    
    cox_models = list(
      gender = cox_gender,
      period = cox_period,
      interaction = cox_interaction
    ),
    
    ph_tests = list(
      gender = ph_gender,
      period = ph_period,
      interaction = ph_interaction
    ),
    
    validation = validation_results,
    validation_models = validation_models
  )
  
  return(results)
}

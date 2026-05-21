

# ------------------------------------------------------------------------------
# Function 1: Core Data Preparation Engine
# ------------------------------------------------------------------------------

prepare_analysis_data <- function(data, outcomes, predictors, custom_covariates = NULL) {
  
  base_cols <- c("ID", outcomes)
  required_cols <- unique(c(base_cols, custom_covariates))
  
  missing_cols <- setdiff(required_cols, colnames(data))
  if (length(missing_cols) > 0) {
    stop("Missing required columns in dataset: ", paste(missing_cols, collapse = ", "))
  }
  
  data %>%
    dplyr::mutate(
      Precipitation = if_else(Precipitation == 'Yes', 1, 0),
      Clouds = if_else(Clouds == 'Yes', 1, 0)
    ) %>%
    dplyr::select(all_of(required_cols), all_of(predictors)) %>%
    tidyr::pivot_longer(
      cols = all_of(predictors),
      names_to = 'weather_metric',   
      values_to = 'weather_value',
      values_transform = list(weather_value = as.numeric)
    )
}


# ------------------------------------------------------------------------------
# Function 2: Custom Two-Model Fitting & ANOVA Testing Engine
# ------------------------------------------------------------------------------

compare_custom_mixed_models <- function(input_frame, outcome, predictor, formula_str_1, formula_str_2) {
  
  # 1. Smart Scaling Assessment (Predictor Inspection)
  unique_preds <- unique(na.omit(input_frame$weather_value))
  is_pred_binary <- all(unique_preds %in% c(0, 1))
  
  scale_context <- if_else(!is_pred_binary, "Scaled (1 SD change)", "Unscaled Binary (0 vs 1 change)")
  if(!is_pred_binary) {
    input_frame <- input_frame %>% dplyr::mutate(weather_value = as.numeric(scale(weather_value)))
  }
  
  # 2. Dynamic Outcome Inspection (Checking outcome instead of predictor)
  outcome_values <- na.omit(input_frame[[outcome]])
  unique_outcome_vals <- unique(outcome_values)
  
  is_linear <- length(unique_outcome_vals) != 2
  
  # 3. String Interpolation to Real Formulas
  f1 <- as.formula(stringr::str_glue(formula_str_1))
  f2 <- as.formula(stringr::str_glue(formula_str_2))
  
  # Construct an explicit return environment container
  fitted_models <- list(model1 = NULL, model2 = NULL)
  
  # 1. Attempt to fit the baseline model (m1)
  fitted_models$model1 <- tryCatch({
    if (is_linear) {
      lmer(f1, data = input_frame, control = lmerControl(optimizer = "bobyqa"))
    } else {
      glmer(f1, family = binomial, data = input_frame, control = glmerControl(optimizer = "bobyqa"))
    }
  }, error = function(e) {
    warning("Baseline model (m1) failed for ", outcome, " by ", predictor, ": ", e$message)
    return(NULL)
  })
  
  # 2. Attempt to fit the complex model (m2) ONLY if the baseline model succeeded
  if (!is.null(fitted_models$model1)) {
    fitted_models$model2 <- tryCatch({
      if (is_linear) {
        lmer(f2, data = input_frame, control = lmerControl(optimizer = "bobyqa"))
      } else {
        glmer(f2, family = binomial, data = input_frame, control = glmerControl(optimizer = "bobyqa"))
      }
    }, error = function(e) {
      # Log the failure but do not throw away model1
      warning("Slope model (m2) failed/converged poorly for ", outcome, " by ", predictor, ": ", e$message)
      return(NULL)
    })
  }
  
  # Fail-safe exit if either model components crash
  if (is.null(fitted_models)) return(NULL)
  
  # Extract models out of our valid wrapper list object
  model1 <- fitted_models$model1
  model2 <- fitted_models$model2
  print(model1)
  
  # 5. Execute Comparative Likelihood Ratio Test via ANOVA
  anova_test <- anova(model1, model2)
  print(anova_test)
}




# ------------------------------------------------------------------------------
# Function 3: Main Execution Pipeline Wrapper
# ------------------------------------------------------------------------------

run_comparison_pipeline <- function(prepared_data,
                                    model_1_template,
                                    model_2_template,
                                    outcomes_vector,
                                    predictor_vector) {
  comparison_summaries <- list()
  
  for (outcome in outcomes_vector) {
    for (predictor in predictor_vector) {
      result_name <- paste0(outcome, "_by_", predictor)
      specific_input_frame <- prepared_data %>% dplyr::filter(weather_metric == predictor)
      
      comparison_result <- compare_custom_mixed_models(
        input_frame    = specific_input_frame,
        outcome        = outcome,
        predictor      = predictor,
        formula_str_1  = model_1_template,
        formula_str_2  = model_2_template
      )
      
      if (!is.null(comparison_result)) {
        comparison_summaries[[result_name]] <- comparison_result
      }
    }
  }
  
}


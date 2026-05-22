# ------------------------------------------------------------------------------
# Function 1: Core Data Preparation Engine
# ------------------------------------------------------------------------------
prepare_analysis_data <- function(data, outcome, predictors, custom_covariates) {
  
  base_cols <- c("ID", outcome)
  required_cols <- unique(c(base_cols, custom_covariates))
  
  missing_cols <- setdiff(required_cols, colnames(data))
  if (length(missing_cols) > 0) {
    stop("Missing required columns in dataset: ", paste(missing_cols, collapse = ", "))
  }
  
  data %>%
    dplyr::select(all_of(required_cols), all_of(predictors)) %>%
    tidyr::pivot_longer(
      cols = all_of(predictors),
      names_to = 'weather_metric',   
      values_to = 'weather_value',
      values_transform = list(weather_value = as.numeric)
    )
}

# ------------------------------------------------------------------------------
# Function 2: Custom Two-Model Fitting & Automated Selection Engine
# ------------------------------------------------------------------------------
compare_custom_mixed_models <- function(input_frame, outcome, predictor, formula_str_1, formula_str_2) {
  
  # 1. Smart Scaling Assessment (Predictor Inspection)
  unique_preds <- unique(na.omit(input_frame$weather_value))
  is_pred_binary <- all(unique_preds %in% c(0, 1))
  
  scale_context <- if_else(!is_pred_binary, "Scaled (1 SD change)", "Unscaled Binary (0 vs 1 change)")
  if(!is_pred_binary) {
    input_frame <- input_frame %>% dplyr::mutate(weather_value = as.numeric(scale(weather_value)))
  }
  
  # 2. Dynamic Outcome Inspection
  outcome_values <- na.omit(input_frame[[outcome]])
  unique_outcome_vals <- unique(outcome_values)
  is_linear <- length(unique_outcome_vals) != 2
  
  # Interpolate dynamic formulas
  f1 <- as.formula(stringr::str_glue(formula_str_1))
  f2 <- as.formula(stringr::str_glue(formula_str_2))
  
  # Environment container for safe tryCatch abstraction
  fitted_models <- list(model1 = NULL, model2 = NULL)
  
  # Fit baseline model (m1)
  fitted_models$model1 <- tryCatch({
    if (is_linear) {
      lmer(f1, data = input_frame, REML = FALSE, control = lmerControl(optimizer = "bobyqa"))
    } else {
      glmer(f1, family = binomial, data = input_frame, control = glmerControl(optimizer = "bobyqa"))
    }
  }, error = function(e) {
    warning("Baseline model (m1) failed for ", outcome, " by ", predictor, ": ", e$message)
    return(NULL)
  })
  
  # Fit complex model (m2) ONLY if baseline succeeded
  if (!is.null(fitted_models$model1)) {
    fitted_models$model2 <- tryCatch({
      if (is_linear) {
        lmer(f2, data = input_frame, REML = FALSE, control = lmerControl(optimizer = "bobyqa"))
      } else {
        glmer(f2, family = binomial, data = input_frame, control = glmerControl(optimizer = "bobyqa"))
      }
    }, error = function(e) {
      warning("Slope model (m2) failed/converged poorly for ", outcome, " by ", predictor, ": ", e$message)
      return(NULL)
    })
  }
  
  # Safety Check: If baseline completely failed, we cannot proceed
  if (is.null(fitted_models$model1)) return(NULL)
  
  model_int <- fitted_models$model1
  model_slp <- fitted_models$model2
  
  # ----------------------------------------------------------------------------
  # YOUR AUTOMATED MODEL SELECTION LOGIC
  # ----------------------------------------------------------------------------
  # If model 2 completely failed to converge or fit, immediately fallback to model 1
  if (is.null(model_slp)) {
    winning_model <- model_int
    reason <- "Random Intercept (Slope model failed to fit entirely)"
  } else {
    singular_status <- isSingular(model_slp)
    
    if(singular_status) {
      winning_model <- model_int
      reason <- "Random Intercept (Slope model was singular)"
    } else {
      comp <- anova(model_int, model_slp)
      p_val <- comp[["Pr(>Chisq)"]][2]
      
      if(!is.na(p_val) && p_val < 0.05) {
        winning_model <- model_slp
        reason <- paste0("Random Slope (p = ", round(p_val, 4), ")")
      } else {
        winning_model <- model_int
        reason <- paste0("Random Intercept (p = ", round(p_val, 4), ")")
      }
    }
  }
  
  # 5. Extract summary and slice out just the weather metric row
  tidy_estimates <- broom.mixed::tidy(winning_model,conf.int = TRUE)
  
  filtered_weather <- tidy_estimates %>% 
    dplyr::filter(term == "weather_value") %>%
    dplyr::mutate(
      weather_metric     = predictor,
      model_used         = reason,
      variable_treatment = scale_context,
      outcome_type       = if_else(is_linear, "Linear (lmer)", "Binary (glmer)")
    ) 
  
  # 6. Apply Odds Ratio calculations ONLY for binary outcomes
  if (!is_linear) {
    filtered_weather <- filtered_weather %>%
      dplyr::mutate(
        odds_ratio   = exp(estimate),
        or_conf_low  = exp(conf.low),
        or_conf_high = exp(conf.high)
      )
  } else {
    filtered_weather <- filtered_weather %>%
      dplyr::mutate(
        odds_ratio   = NA_real_,
        or_conf_low  = NA_real_,
        or_conf_high = NA_real_
      )
  }
  
  return(filtered_weather)
}

# ------------------------------------------------------------------------------
# Function 3: Main Execution Pipeline Wrapper
# ------------------------------------------------------------------------------
run_comparison_pipeline <- function(prepared_data,
                                    model_1_template,
                                    model_2_template,
                                    outcome_vector,
                                    predictor_vector) {
  comparison_summaries <- list()
  
  for (predictor in predictor_vector) {
    result_name <- paste0(outcome_vector, "_by_", predictor)
    specific_input_frame <- prepared_data %>% dplyr::filter(weather_metric == predictor)
    
    comparison_result <- compare_custom_mixed_models(
      input_frame    = specific_input_frame,
      outcome        = outcome_vector,
      predictor      = predictor,
      formula_str_1  = model_1_template,
      formula_str_2  = model_2_template
    )
    
    if (!is.null(comparison_result)) {
      comparison_summaries[[result_name]] <- comparison_result
    }
  }
  
  if (length(comparison_summaries) > 0) {
    return(bind_rows(comparison_summaries, .id = "model_pair"))
  } else {
    return(NULL)
  }
}

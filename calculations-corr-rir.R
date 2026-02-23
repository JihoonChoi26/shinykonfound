################################################################################
### Load Packages
################################################################################

library(shiny)
library(tidyverse)
library(konfound)



################################################################################
### Correlation-Based RIR
### Supports both LM (continuous) and GLM (dichotomous/logistic)
################################################################################

get_corr_rir_results <- function(input_corr_rir, model_type = "lm") {
  
  
  ##########################################################################
  ### LM pathway (Continuous > Linear model > Correlation-Based RIR)
  ##########################################################################
  
  if (model_type == "lm") {
    
    
    ##########################################################################
    ### Validate user input values
    ##########################################################################
    
    validate(
      need(is.numeric(input_corr_rir$est_effect_corr_rir_lm_ee) &
             is.numeric(input_corr_rir$std_error_corr_rir_lm_ee) &
             is.numeric(input_corr_rir$n_obs_corr_rir_lm_ee) &
             is.numeric(input_corr_rir$n_covariates_corr_rir_lm_ee),
           "Did not run! Did you enter numbers for the estimated effect, standard error, number of observations, and number of covariates? Please change any of these that are not a number."),
      need(input_corr_rir$n_obs_corr_rir_lm_ee > (input_corr_rir$n_covariates_corr_rir_lm_ee + 2),
           "Did not run! There are too few observations relative to the number of observations and covariates. Please specify a less complex model to use KonFound-It."),
      need(input_corr_rir$std_error_corr_rir_lm_ee > 0,
           "Did not run! Standard error needs to be greater than zero.")
    )
    
    
    ##########################################################################
    ### GENERATE CORR_RIR OUTPUT (LM) with Estimated Effects
    ##########################################################################
    
    r_output <- 
      capture.output(
        pkonfound(
          est_eff = as.numeric(input_corr_rir$est_effect_corr_rir_lm_ee),
          std_err = as.numeric(input_corr_rir$std_error_corr_rir_lm_ee),
          n_obs = as.numeric(input_corr_rir$n_obs_corr_rir_lm_ee),
          n_covariates = as.numeric(input_corr_rir$n_covariates_corr_rir_lm_ee),
          index = "corr_RIR",
          to_return = "print"
        )
      )
    
    raw_calc <- 
      pkonfound(
        est_eff = as.numeric(input_corr_rir$est_effect_corr_rir_lm_ee),
        std_err = as.numeric(input_corr_rir$std_error_corr_rir_lm_ee),
        n_obs = as.numeric(input_corr_rir$n_obs_corr_rir_lm_ee),
        n_covariates = as.numeric(input_corr_rir$n_covariates_corr_rir_lm_ee),
        index = "corr_RIR",
        to_return = "raw_output"
      )
    
    ## local copies of user inputs for the HTML builder
    est_eff_entered <- input_corr_rir$est_effect_corr_rir_lm_ee
    n_obs_entered   <- input_corr_rir$n_obs_corr_rir_lm_ee
    
    
    
  ##########################################################################
  ### GLM pathway (Dichotomous > Logistic model > Correlation-Based RIR)
  ##########################################################################
    
  } else {
    
    
    ##########################################################################
    ### Validate user input values
    ##########################################################################
    
    validate(
      need(is.numeric(input_corr_rir$est_effect_corr_rir_glm_ee) &
             is.numeric(input_corr_rir$std_error_corr_rir_glm_ee) &
             is.numeric(input_corr_rir$n_obs_corr_rir_glm_ee) &
             is.numeric(input_corr_rir$n_covariates_corr_rir_glm_ee),
           "Did not run! Did you enter numbers for the estimated effect, standard error, number of observations, and number of covariates? Please change any of these that are not a number."),
      need(input_corr_rir$n_obs_corr_rir_glm_ee > (input_corr_rir$n_covariates_corr_rir_glm_ee + 2),
           "Did not run! There are too few observations relative to the number of observations and covariates. Please specify a less complex model to use KonFound-It."),
      need(input_corr_rir$std_error_corr_rir_glm_ee > 0,
           "Did not run! Standard error needs to be greater than zero.")
    )
    
    
    ##########################################################################
    ### GENERATE CORR_RIR OUTPUT (GLM, logit) with Estimated Effects
    ##########################################################################
    
    r_output <- 
      capture.output(
        pkonfound(
          est_eff = as.numeric(input_corr_rir$est_effect_corr_rir_glm_ee),
          std_err = as.numeric(input_corr_rir$std_error_corr_rir_glm_ee),
          n_obs = as.numeric(input_corr_rir$n_obs_corr_rir_glm_ee),
          n_covariates = as.numeric(input_corr_rir$n_covariates_corr_rir_glm_ee),
          index = "corr_RIR",
          link = "logit",
          to_return = "print"
        )
      )
    
    raw_calc <- 
      pkonfound(
        est_eff = as.numeric(input_corr_rir$est_effect_corr_rir_glm_ee),
        std_err = as.numeric(input_corr_rir$std_error_corr_rir_glm_ee),
        n_obs = as.numeric(input_corr_rir$n_obs_corr_rir_glm_ee),
        n_covariates = as.numeric(input_corr_rir$n_covariates_corr_rir_glm_ee),
        index = "corr_RIR",
        link = "logit",
        to_return = "raw_output"
      )
    
    ## local copies of user inputs for the HTML builder
    est_eff_entered <- input_corr_rir$est_effect_corr_rir_glm_ee
    n_obs_entered   <- input_corr_rir$n_obs_corr_rir_glm_ee
    
  }
  
  
  
  
  
  ##########################################################################
  ### Construct output text (shared by LM and GLM)
  ##########################################################################
  
  ## Extract values from raw_calc
  stat_type    <- raw_calc$stat_type       # "t" for LM, "z" for GLM
  observed_r   <- raw_calc$observed_r
  critical_r   <- raw_calc$critical_r
  p_value      <- raw_calc$p_value
  RIR_perc     <- raw_calc$RIR_perc
  RIR          <- raw_calc$RIR
  is_sig       <- (p_value < 0.05)
  
  ## Model description
  if (model_type == "lm") {
    model_desc <- "a linear model (OLS)"
    stat_desc  <- paste0(
      "The observed partial correlation (r_obs) implied by the ",
      stat_type, "-statistic is ", sprintf("%.3f", abs(observed_r)),
      ", and the critical partial correlation (r_crit) at alpha = 0.05 is ",
      sprintf("%.3f", abs(critical_r)), "."
    )
  } else {
    model_desc <- "a generalized linear model (GLM, logit link)"
    stat_desc  <- paste0(
      "The observed correlation-equivalent index (r_obs) implied by the Wald ",
      stat_type, "-statistic is ", sprintf("%.3f", abs(observed_r)),
      ", and the critical correlation-equivalent index (r_crit) at alpha = 0.05 is ",
      sprintf("%.3f", abs(critical_r)), "."
    )
  }
  
  ## Nullify vs. sustain
  if (is_sig) {
    action_text <- paste0(
      sprintf("%.3f", RIR_perc * 100), "% of the observed estimate of ",
      est_eff_entered,
      " would have to be due to bias to nullify the inference ",
      "(lose statistical significance). ",
      "This implies replacing ", RIR, " of ", n_obs_entered,
      " observations (", sprintf("%.3f", RIR_perc * 100), 
      "%) with zero-effect data points."
    )
    interpretation <- paste0(
      "This RIR value represents the proportion of the data that would have to be ",
      "replaced with zero-effect data points for the observed relationship to lose ",
      "statistical significance."
    )
  } else {
    action_text <- paste0(
      sprintf("%.3f", RIR_perc * 100), "% of the observed estimate of ",
      est_eff_entered,
      " would need to be strengthened by replacement to sustain an inference ",
      "(reach statistical significance). ",
      "This implies replacing ", RIR, " of ", n_obs_entered,
      " observations (", sprintf("%.3f", RIR_perc * 100), 
      "%) with data points at the threshold for statistical significance."
    )
    interpretation <- paste0(
      "This RIR value represents the proportion of the data that would have to be ",
      "replaced with data points at the threshold for statistical significance for ",
      "the result to become statistically significant."
    )
  }
  
  ## z-based diagnostic reference (GLM only)
  if (model_type == "glm") {
    z_ref_text <- paste0(
      "<br><br>",
      "<strong>z-Based Reference (conversion-quality diagnostic):</strong><br>",
      "For GLM, the correlation-equivalent index r is derived from the Wald z ",
      "via a nonlinear mapping that depends on effective degrees of freedom. ",
      "The z-based replacement fraction (free of this dependency) is ",
      sprintf("%.3f", raw_calc$RIR_z_perc * 100), "%, with RIR_z = ",
      raw_calc$RIR_z, ". ",
      "The r-based and z-based fractions converge for large samples."
    )
  } else {
    z_ref_text <- ""
  }
  
  
  ## Assemble full HTML output
  corr_rir_output <- 
    paste0(
      "<strong>Correlation-Based Robustness of Inference to Replacement (RIR):</strong>",
      "<br><br>",
      
      "This function calculates the number of data points that would need to be ",
      "replaced to ", 
      if (is_sig) "nullify" else "sustain",
      " the inference based on ", model_desc, ". ",
      "Replacement is assumed to occur uniformly across the distribution of ",
      "observations.<br><br>",
      
      stat_desc, "<br><br>",
      
      "RIR = ", RIR, "<br><br>",
      
      action_text, "<br><br>",
      
      interpretation,
      z_ref_text,
      "<br><br>",
      
      "This analysis assumes the use of default parameters. For greater flexibility, ",
      "use the R or Stata versions of the konfound package, beginning with ",
      "the advanced code provided below on this page.<br>",
      "<hr>",
      "<em>Calculated with konfound R package version </em>", packageVersion("konfound")
    )
  
  
  
  
  
  ##########################################################################
  ### Return both text and plot separately
  ##########################################################################
  
  corr_rir_results <-
    list(
      text = corr_rir_output,
      plot_message = "No graphical output for this analysis.",
      raw = r_output
    )
  
  return(corr_rir_results)  
  
}

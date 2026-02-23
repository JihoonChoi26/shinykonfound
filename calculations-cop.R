################################################################################
### Load Packages
################################################################################

library(shiny)
library(tidyverse)
library(konfound)



################################################################################
### COP
################################################################################

## Helper: build COP HTML output from raw_calc and user inputs
build_cop_html <- function(raw_calc, eff_thr, FR2max) {
  
  ## extract individual correlations from the cor_Corr matrix
  ## Matrix order is [Y, X, Z, CV] (see cop_pse_auxiliary.R, line 132)
  cor_mat <- raw_calc$cor_Corr
  r_xcv <- abs(cor_mat[2, 4]) # |corr(X, CV)|
  r_ycv <- abs(cor_mat[1, 4]) # |corr(Y, CV)|
  r_xz  <- abs(cor_mat[2, 3]) # |corr(X, Z)|
  r_yz  <- abs(cor_mat[1, 3]) # |corr(Y, Z)|
  
  impact_cv    <- raw_calc$`impact_cv (r_xcv*r_ycv)`
  impact_obs   <- raw_calc$`impact_obs (r_xz*r_yz)`
  impact_ratio <- raw_calc$impact_ratio
  
  ## build "Corresponding Impact" section
  if (impact_obs < 1e-10) {
    impact_text <- paste0(
      sprintf("r_xcv * r_ycv = %.4f * %.4f = %.4f.", r_xcv, r_ycv, impact_cv),
      "<br>The impact of observed covariates is near zero; ratio not reported.<br><br>"
    )
  } else {
    impact_text <- paste0(
      sprintf(
        "r_xcv * r_ycv = %.4f * %.4f = %.4f, which is %.0f%% of the impact of the ",
        r_xcv, r_ycv, impact_cv, impact_ratio * 100
      ),
      sprintf(
        "<br>observed covariates (R_XZ * R_YZ = %.4f * %.4f = %.4f).<br><br>",
        r_xz, r_yz, impact_obs
      )
    )
  }

  ## build "Threshold Based on Statistical Significance" section
  delta_sig <- raw_calc$delta_sig
  if (!is.null(delta_sig) && !is.na(delta_sig)) {
    sig_text <- paste0(
      sprintf(
        "The delta threshold for statistical significance is %.3f. ",
        delta_sig
      ),
      sprintf(
        "This requires a CV (omitted confounder) with partial correlations "
      ),
      sprintf(
        "r_xcv|z ~ %.4f (between X and CV given Z) and ",
        raw_calc$rxcvGz_sig
      ),
      sprintf(
        "r_ycv|z ~ %.4f (between Y and CV given Z).<br><br>",
        raw_calc$rycvGz_sig
      )
    )
  } else {
    sig_text <- paste0(
      "Statistical-significance COP could not be computed.<br><br>"
    )
  }
  
  ## assemble full HTML
  cop_output <- paste0(
    
    ## Title
    "<strong>Coefficient of Proportionality (COP):</strong><br><br>",
    
    ## Section 1: Background                                 
    "<strong>Background</strong><br>",
    "This function calculates a correlation-based coefficient of proportionality ",
    "(delta_Correlation) along with Oster's delta*. The correlation-based COP ",
    "does not depend on the specification of a baseline model.<br><br>",
    
    ## Section 2: COP                                          
    "<strong>COP</strong><br>",
    "The correlation-based delta (delta_Correlation) is ",
    sprintf("%.3f", raw_calc$delta_Correlation),           # was delta_exact
    ", and delta* is ",
    sprintf("%.3f", raw_calc$`delta*`),
    " (assuming no covariates in the baseline model M1).<br><br>",
    
    ## Section 3: Corresponding Impact of a Confounding Variable  
    "<strong>Corresponding Impact of a Confounding Variable</strong><br>",
    "The corresponding impact (Frank, 2000) of the unobserved covariate(s) necessary ",
    "to satisfy the specified conditions (eff_thr = ", eff_thr,
    " and FR2max = ", sprintf("%.2f", FR2max), ") is<br>",
    impact_text,
    "Through the product r_xcv * r_ycv, Frank's impact accounts for the relationship ",
    "of the covariate to the outcome (Y) as well as the focal predictor (X). ",
    "See the konfound command with index = \"IT\" for details of the Impact Threshold ",
    "for a Confounding Variable (ITCV).<br><br>",
    
    ## Section 4: Threshold Based on Statistical Significance     
    "<strong>Threshold Based on Statistical Significance</strong><br>",
    sig_text,
    
    ## Footer                                                       
    "This analysis assumes the use of default parameters. For greater flexibility, use the R or Stata versions",
    " of the konfound package, beginning with the advanced code provided below on this page.<br>",
    "<hr>",
    "<em>Calculated with konfound R package version </em>", packageVersion("konfound")
  )
  
  return(cop_output)
}
  
get_cop_results <- function(input_cop) {
  
    
  ##########################################################################
  ### Estimated Effects condition for COP
  ##########################################################################
  
  if(input_cop$Uncertainty_COP == 'EstEff') {
      
    
    ##########################################################################
    ### Validate user input values
    ##########################################################################
    
    validate(
      need(is.numeric(input_cop$est_effect_cop_ee) &
             is.numeric(input_cop$std_err_cop_ee) &
             is.numeric(input_cop$n_obs_cop_ee) &
             is.numeric(input_cop$n_covariates_cop_ee) &
             is.numeric(input_cop$sdx_cop_ee) &
             is.numeric(input_cop$sdy_cop_ee) &
             is.numeric(input_cop$R2_cop_ee) & 
             is.numeric(input_cop$eff_thr_cop_ee) &
             is.numeric(input_cop$FR2max_cop_ee), 
           "Did not run! Did you enter numbers for the estimated effect, standard error, number of observations, and number of covariates? Please change any of these that are not a number."),
      need(input_cop$n_obs_cop_ee > (input_cop$n_covariates_cop_ee + 2), 
           "Did not run! There are too few observations relative to the number of observations and covariates. Please specify a less complex model to use KonFound-It."),
      need(input_cop$std_err_cop_ee > 0, 
           "Did not run! Standard error needs to be greater than zero."),
      need(input_cop$sdx_cop_ee > 0, 
           "Did not run! Standard deviation of x needs to be greater than zero."),
      need(input_cop$sdy_cop_ee > 0, 
           "Did not run! Standard deviation of y needs to be greater than zero."),
      need(input_cop$R2_cop_ee > 0, 
           "Did not run! R2 needs to be greater than zero."),
      need(input_cop$R2_cop_ee < 1, 
           "Did not run! R2 needs to be less than one"),
      need(input_cop$FR2max_cop_ee < 1, 
           "Did not run! R2 Max needs to be less than 1."),
      need(input_cop$FR2max_cop_ee > input_cop$R2_cop_ee, 
           "Did not run! R2 Max needs to be greater than R2."),
      need(1 - ((input_cop$sdy_cop_ee^2 / input_cop$sdx_cop_ee^2) * (1 - input_cop$R2_cop_ee) / ((input_cop$n_obs_cop_ee - input_cop$n_covariates_cop_ee - 2)*input_cop$std_err_cop_ee^2)) > 0, "Did not run! Entered values produced Rxz^2 < 0. Consider adding more significant digits to your entered values.")
    )
    
    
    ##########################################################################
    ### GENERATE COP OUTPUT (AND PLOT) with Estimated Effects
    ##########################################################################
    
    r_output <- 
      capture.output(
        pkonfound(
          est_eff = as.numeric(input_cop$est_effect_cop_ee),
          std_err = as.numeric(input_cop$std_err_cop_ee),
          n_obs = as.numeric(input_cop$n_obs_cop_ee),
          n_covariates = as.numeric(input_cop$n_covariates_cop_ee),
          sdx = as.numeric(input_cop$sdx_cop_ee),
          sdy = as.numeric(input_cop$sdy_cop_ee),
          R2 = as.numeric(input_cop$R2_cop_ee),
          eff_thr = as.numeric(input_cop$eff_thr_cop_ee),
          FR2max = as.numeric(input_cop$FR2max_cop_ee),
          index = "COP",
          to_return = "print"
        )
      )
    
    raw_calc <- 
      pkonfound(
        est_eff = as.numeric(input_cop$est_effect_cop_ee),
        std_err = as.numeric(input_cop$std_err_cop_ee),
        n_obs = as.numeric(input_cop$n_obs_cop_ee),
        n_covariates = as.numeric(input_cop$n_covariates_cop_ee),
        sdx = as.numeric(input_cop$sdx_cop_ee),
        sdy = as.numeric(input_cop$sdy_cop_ee),
        R2 = as.numeric(input_cop$R2_cop_ee),
        eff_thr = as.numeric(input_cop$eff_thr_cop_ee),
        FR2max = as.numeric(input_cop$FR2max_cop_ee),
        index = "COP",
        to_return = "raw_output"
      )
    
    cop_plot <- raw_calc$Figure
    
    cop_output <- build_cop_html(
      raw_calc = raw_calc,
      eff_thr  = as.numeric(input_cop$eff_thr_cop_ee),
      FR2max   = as.numeric(input_cop$FR2max_cop_ee)
    )
    
    
    
    
    
    
    
    ############################################################################
    ### Confidence Interval condition for COP
    ############################################################################
    
  } else {
      
      ##########################################################################
      ### Validate user input values
      ##########################################################################
      

    validate(
      need(is.numeric(input_cop$lower_bnd_cop_ci) &
             is.numeric(input_cop$upper_bnd_cop_ci) &
             is.numeric(input_cop$n_obs_cop_ci) &
             is.numeric(input_cop$n_covariates_cop_ci) &
             is.numeric(input_cop$sdx_cop_ci) &
             is.numeric(input_cop$sdy_cop_ci) &
             is.numeric(input_cop$R2_cop_ci) & 
             is.numeric(input_cop$eff_thr_cop_ci) &
             is.numeric(input_cop$FR2max_cop_ci), 
           "Did not run! Did you enter numbers for the estimated effect, standard error, number of observations, and number of covariates? Please change any of these that are not a number."),
      need(input_cop$n_obs_cop_ci > (input_cop$n_covariates_cop_ci + 2), 
           "Did not run! There are too few observations relative to the number of observations and covariates. Please specify a less complex model to use KonFound-It."),
      need(input_cop$sdx_cop_ci > 0, 
           "Did not run! Standard deviation of x needs to be greater than zero."),
      need(input_cop$sdy_cop_ci > 0, 
           "Did not run! Standard deviation of y needs to be greater than zero."),
      need(input_cop$R2_cop_ci > 0, 
           "Did not run! R2 needs to be greater than zero."),
      need(input_cop$R2_cop_ci < 1, 
           "Did not run! R2 needs to be less than one"),
      need(input_cop$FR2max_cop_ci < 1, 
           "Did not run! R2 Max needs to be less than 1."),
      need(input_cop$FR2max_cop_ci > input_cop$R2_cop_ci, 
           "Did not run! R2 Max needs to be greater than R2."),
      need(input_cop$upper_bnd_cop_ci > input_cop$lower_bnd_cop_ci,
           paste0("Did not run! The upper bound needs to be greater than the lower bound.",
                  " The upper bound you entered of ", input_cop$upper_bnd_cop_ci, 
                  " is less than or equal than the lower bound of ", 
                  input_cop$lower_bnd_cop_ci, "."
           )
      )
    )
    
    
    ##########################################################################
    ### GENERATE COP OUTPUT (AND PLOT) with Confidence Interval
    ##########################################################################
    
    r_output <- 
      capture.output(
        pkonfound(
          lower_bound = as.numeric(input_cop$lower_bnd_cop_ci),
          upper_bound = as.numeric(input_cop$upper_bnd_cop_ci),
          n_obs = as.numeric(input_cop$n_obs_cop_ci),
          n_covariates = as.numeric(input_cop$n_covariates_cop_ci),
          sdx = as.numeric(input_cop$sdx_cop_ci),
          sdy = as.numeric(input_cop$sdy_cop_ci),
          R2 = as.numeric(input_cop$R2_cop_ci),
          eff_thr = as.numeric(input_cop$eff_thr_cop_ci),
          FR2max = as.numeric(input_cop$FR2max_cop_ci),
          index = "COP",
          to_return = "print"
        )
      )
    
    raw_calc <- 
      pkonfound(
        lower_bound = as.numeric(input_cop$lower_bnd_cop_ci),
        upper_bound = as.numeric(input_cop$upper_bnd_cop_ci),
        n_obs = as.numeric(input_cop$n_obs_cop_ci),
        n_covariates = as.numeric(input_cop$n_covariates_cop_ci),
        sdx = as.numeric(input_cop$sdx_cop_ci),
        sdy = as.numeric(input_cop$sdy_cop_ci),
        R2 = as.numeric(input_cop$R2_cop_ci),
        eff_thr = as.numeric(input_cop$eff_thr_cop_ci),
        FR2max = as.numeric(input_cop$FR2max_cop_ci),
        index = "COP",
        to_return = "raw_output"
      )

    cop_plot <- raw_calc$Figure
        
    cop_output <- build_cop_html(
      raw_calc = raw_calc,
      eff_thr  = as.numeric(input_cop$eff_thr_cop_ci),
      FR2max   = as.numeric(input_cop$FR2max_cop_ci)
    )
    
  }
  
  
  
  
  
  ##########################################################################
  ### Return both text and plot separately
  ##########################################################################
  
  cop_results <-
    list(
      text = cop_output,
      plot = raw_calc$Figure,
      raw = r_output
    )
  
  return(cop_results)  
  
}


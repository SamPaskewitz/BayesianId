#' Fit nested regression submodels and compute Bayes factors (for Bayesian Model Averaging: BMA).
#'
#' @param full_model An object representing the full model, i.e. the model that includes all possible terms.
#' @param prior_main_probs Optional: a named vector giving the prior inclusion probabilities for main effects. By default (if NULL) these are set to 0.5.
#' @param prior_intr_condprobs Optional: a named vector giving the prior inclusion conditional probabilities for interactions (given that the necessary main effects/lower order interactions are present. By default (if NULL) these are set to 0.5 if there are interactions, are to NULL if there are no interactions.
#' @returns An object of class "bma".
#' @details
#' Fully Bayesian estimation is supported using "breg" model objects obtained using the "breg_laplace" or "breg_mcmc" functions (from this package).
#' Most maximum likelihood model fits (e.g. using the built in "glm" function) are supported with the BIC approximation.
#' See the vignette "intro-to-bma.Rmd" for an explanation of how to use this function and interpret results.
#' @export
#'
bma = function(full_model,
               prior_main_probs = NULL,
               prior_intr_condprobs = NULL
){
  # get info about submodels (full model plus restricted models)
  model_info = submodels(formula(full_model))

  # use default prior probs if not manually specified
  if(is.null(prior_main_probs)){ # default
    prior_main_probs = rep(0.5, times = model_info$n_main)
    names(prior_main_probs) = model_info$main_names
  }
  if(is.null(prior_intr_condprobs)){
    if(is.null(model_info$intr_names)){ # default if there are no interactions
      prior_intr_condprobs = NULL
    }
    else{ # default if there are interactions
      prior_intr_condprobs = rep(0.5, times = model_info$n_intr)
      names(prior_intr_condprobs) = model_info$intr_names
    }
  }

  # convert prior term inclusion probabilities to model probabilities
  prior_model_probs = probs_term_to_model(prior_main_probs, prior_intr_condprobs, model_info)

  # get marginal term inclusion probabilities
  if(model_info$n_intr == 0){ # no interactions
    prior_term_probs = prior_main_probs
  }
  else{ # have interactions -> get back from models
    prior_term_probs = probs_model_to_term(prior_model_probs, model_info)
  }

  # fit all submodels
  fit_list = fit_submodels(full_model, model_info)

  # compute Bayes factors and posterior model odds/probabilities
  log_evidence = model_log_evidence(fit_list)
  bfs = exp(log_evidence - log_evidence[1])
  prior_model_odds = prior_model_probs/prior_model_probs[1]
  post_model_probs = exp(log_evidence + log(prior_model_probs) - lse(log_evidence + log(prior_model_probs)))
  post_model_odds = post_model_probs/post_model_probs[1]

  # convert model posterior probs to term posterior probs
  post_term_probs = probs_model_to_term(post_model_probs, model_info)

  # convert term prior and posterior probs to odds
  prior_term_odds = bound_ratios(prior_term_probs/(1 - prior_term_probs))
  post_term_odds = bound_ratios(post_term_probs/(1 - post_term_probs))

  # put results together
  output = list(prior_term_odds = prior_term_odds,
                prior_term_probs = prior_term_probs,
                post_term_odds = post_term_odds,
                post_term_probs = post_term_probs,
                term_bfs = bound_ratios(post_term_odds/prior_term_odds),
                prior_model_odds = prior_model_odds,
                prior_model_probs = prior_model_probs,
                post_model_odds = post_model_odds,
                post_model_probs = post_model_probs,
                log_model_evidence = log_evidence,
                model_bfs = bfs,
                fit_list = fit_list,
                model_class = class(full_model),
                model_info = model_info,
                data = model.frame(full_model),
                coef_names = get_coef_names(full_model),
                term_names = model_info$term_names
                )
  data_minus_y = output$data[, output$term_names, drop = FALSE]
  output$is_factor = sapply(data_minus_y, is.factor) | sapply(data_minus_y, is.character)
  output$is_number = sapply(data_minus_y, is.numeric) | sapply(data_minus_y, is.integer)
  class(output) = "bma"

  return(output)
}

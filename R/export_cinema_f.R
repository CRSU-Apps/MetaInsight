#' @title export_cinema
#' @description Prepare project into a JSON format that CINeMA can read.
#' @inheritParams common_params
#' @param gemtc_results Output from `bayes_model()`, including `mtcResults` and `mtcNetwork`.
#' If this parameter is `NULL` then the frequentist analysis results found in 'contributions' are used.
#' If it is not `NULL` then the Bayesian analysis results contained in this parameter are used. Defaults to `NULL`.
#' @param anohe Data frame of pairwise and global heterogeneity statistics, created by `bayes_anohe()`.
#' Only used when `gemtc_results` is supplied. Defaults to `NULL`.
#' @return JSON string with the following structure:
#' A named list of lists. The top level list contains items:
#' - "project" Information for CINeMA project
#'   - "CM" Contribution matrices
#'     - "contributionMatrices" output from `.PrepareAnalysisForCinema()`
#'   - "format" Data format. Always "long"
#'   - "type" Outcome type. Either "binary" or "continuous"
#'   - "Studies" Study data
#'     - "long" Output from `.PrepareDataForCinema()`
#'
#' @examples
#' configured_data_path <- system.file("extdata", "configured_data.Rds", package = "metainsight")
#' configured_data <- readRDS(configured_data_path)
#'
#' cinema_project <- export_cinema(configured_data = configured_data)
#'
#' writeLines(cinema_project, tempfile(fileext = ".json"))
#'
#' @export
export_cinema <- function(configured_data, gemtc_results = NULL, anohe = NULL, logger = NULL) {

  # check_param_classes() logs its own error message before returning TRUE, so no
  # further logging is needed here. Without a logger, writeLog() calls stop().
  if (check_param_classes("configured_data", "configured_data", logger)) {
    return()
  }

  if (!is.null(gemtc_results) && check_param_classes("gemtc_results", "bayes_model", logger)) {
    return()
  }

  if (!is.null(gemtc_results) && gemtc_results$mtcResults$model$type == "regression") {
    logger |> writeLog(type = "error", "Meta-regression models cannot currently be exported to CINeMA")
    return()
  }

  if (!all(c("rob", "indirectness") %in% names(configured_data$connected_data))) {
    logger |> writeLog(type = "error", "The uploaded data must contain 'rob' and 'indirectness' columns")
    return()
  }

  contributions <- netmeta::netcontrib(
    x = configured_data$freq$netmeta,
    method = "shortestpath",
    study = TRUE
  )

  prepared_data <- .PrepareDataForCinema(
    configured_data$connected_data,
    configured_data$treatments,
    configured_data$outcome
  )
  
  prepared_analysis <- .PrepareAnalysisForCinema(
    contributions,
    configured_data$effects,
    configured_data$outcome_measure,
    gemtc_results,
    configured_data$ranking_option,
    anohe
  )

  prepared_project <- list(
    project = list(
      CM = prepared_analysis,
      format = jsonlite::unbox("long"),
      type = jsonlite::unbox(tolower(configured_data$outcome)),
      studies = list(
        long = prepared_data
      )
    )
  )

  return(jsonlite::toJSON(prepared_project, pretty = TRUE, na = "null"))
}


#' Prepare study contributions into a format that CINeMA can read.
#' This is a named list of lists. The top level list has item named "<TREATMENT_N>:<TREATMENT_M>"
#' where "<TREATMENT_N>" and "<TREATMENT_M>" are the names of 2 treatments. There is an item
#' for every possible comparison in the network.
#' Each item in the second level is a named list of numerical values for the contribution of each
#' study towards the comparison. The name of each item is the name of the relevant study, and
#' every study is included in the list. The values sum to 1.
#'
#' @param study_contributions The contribution matrix calculated by \CRANpkg{gemtc}.
#' @param data The connected dataset
#' @return A List with the described structure.
#' @noRd
.PrepareStudyContibutionsForCinema <- function(study_contributions, data) {
  prepared_contributions <- sapply(
    simplify = FALSE,
    unique(study_contributions$comparison),
    function(comparison) {
      studies_for_comparison <- study_contributions$study[study_contributions$comparison == comparison]
      study_indices <- unlist(
        lapply(
          studies_for_comparison,
          function(study) {
            return(data$StudyID[data$Study == study][1])
          }
        )
      ) |>
        as.character()

      return(
        sapply(
          simplify = FALSE,
          study_indices,
          function(study_id) {
            study <- data$Study[data$StudyID == study_id]
            return(
              jsonlite::unbox(
                100 * study_contributions$contribution[study_contributions$comparison == comparison & study_contributions$study == study]
              )
            )
          }
        )
      )
    }
  )

  return(prepared_contributions)
}

#' Prepare data into a format that CINeMA can read.
#' This is an unnamed list of lists. The top level list contains an item for each study arm,
#' as in long format.
#' Each item in the second level is a named list of study arm properties:
#' - "study" Study name
#' - "id" Unique study ID
#' - "t" Name of treatment
#' - "n" Number of participants
#' - "r" Number of events (binary outcome)
#' - "mean" Mean treatment effect (continuous outcome)
#' - "sd" Standard deviation of treatment effect (continuous outcome)
#' - "indirectness" Indirectness of study
#' - "rob" Risk of bias of study
#'
#' @param data The dataframe used in MetaInsight.
#' @param treatment_ids  Data frame containing treatment names (Label), original tratment names (RawLabel) and IDs (Number).
#' @param outcome_type Type of outcome for which to reorder, either 'continuous' or 'binary'.
#' @return A List with the described structure.
#' @noRd
.PrepareDataForCinema <- function(data, treatment_ids, outcome_type) {

  long_data <- ReinstateTreatmentIds(data, treatment_ids)

  prepared_data <- lapply(
    1:nrow(long_data),
    function(index) {
      item = list()

      item$study <- jsonlite::unbox(long_data[index, "Study"])
      item$id <- jsonlite::unbox(long_data[index, "StudyID"])
      item$t <- jsonlite::unbox(long_data[index, "T"])
      item$n <- jsonlite::unbox(long_data[index, "N"])
      item$rob <- jsonlite::unbox(long_data[index, "rob"])
      item$indirectness <- jsonlite::unbox(long_data[index, "indirectness"])

      if (outcome_type == "binary") {
        item$r <- jsonlite::unbox(long_data[index, "R"])
      } else if (outcome_type == "continuous") {
        item$mean <- jsonlite::unbox(long_data[index, "Mean"])
        item$sd <- jsonlite::unbox(long_data[index, "SD"])
      } else {
        stop(glue::glue("Outcome type '{outcome_type}' not supported"))
      }

      return(item)
    }
  )

  return(prepared_data)
}

#' Prepare analysis into a format that CINeMA can read.
#' This is a named list of lists. The top level list contains items:
#' - "hatmatrix" Hat matrix from {netmeta}
#'   - "colNames" Vector of column names in form "<TREATMENT_N>:<TREATMENT_M>"
#'   - "H" Matrix of matrices
#'   - "model" Type of model: "fixed" or "random"
#'   - "rowNames" Vector of row names in form "<TREATMENT_N>:<TREATMENT_M>"
#'   - "sm" Outcome measure, one of: "OR", "RR", "RD", "MD", "SMD"
#' - "studycontributions" Output from `.PrepareStudyContibutionsForCinema()`
#'
#' @param contributions Contributions from {netmeta}.
#' @param model_type Type of model: "fixed" or "random".
#' @param outcome_measure Outcome measure, one of: "OR", "RR", "RD", "MD", "SMD".
#' @param gemtc_results Output from gemtc, including `mtcResults` and `mtcNetwork` from the list `bayes_model()`.
#' @param ranking_option "desirable" or "undesirable", referring to smaller treatment effects.
#' @param anohe Data frame of pairwise and global heterogeneity statistics, created by `bayes_anohe()`.
#' If this parameter is NULL then the frequentist analysis results found in 'contributions' are used.
#' If it is not NULL then the Bayesian analysis results contained in this parameter are used. Defaults to NULL.
#' @return A List with the described structure.
#' @noRd
.PrepareAnalysisForCinema <- function(contributions, model_type, outcome_measure, gemtc_results = NULL, ranking_option, anohe) {
  hat_matrix <- netmeta::hatmatrix(x = contributions$x, method = "Davies", type = "long")
  if (model_type == "fixed") {
    h <- hat_matrix$common
    study_contributions <- contributions$study.common
  } else if (model_type == "random") {
    h <- hat_matrix$random
    study_contributions <- contributions$study.random
  } else {
    stop(glue::glue("Model type'{model_type}' not supported"))
  }

  if (is.null(gemtc_results)) {
    tau2 <- contributions$x$tau2
    i_squared <- contributions$x$I2
    q_overall <- contributions$x$Q
    q_heterogeneity <- contributions$x$Q.heterogeneity
    q_inconsistency <- contributions$x$Q.inconsistency
  } else {
    tau2 <- summary(gemtc_results$mtcResults)$summaries$quantiles["sd.d", "50%"] ^ 2
    if (is.null(anohe)) {
      i_squared <- NULL
      q_overall <- NULL
    } else {
      i_squared <- anohe[anohe$t1 == "Global", "i2.cons"]
      degrees_of_freedom <- contributions$x$m - (contributions$x$n - 1)
      q_overall <- degrees_of_freedom / (1 - i_squared / 100)
    }
    q_heterogeneity <- NULL
    q_inconsistency <- NULL
  }
  
  nma_col_names = c(
    "Direct",
    "DirectL",
    "DirectU",
    "Indirect",
    "IndirectL",
    "IndirectU",
    "SideIF",
    "SideIFlower",
    "SideIFupper",
    "SideZ",
    "SidePvalue",
    "PropDir",
    "NMA treatment effect",
    "se treat effect",
    "lower CI",
    "upper CI",
    "lower PrI",
    "upper PrI",
    "PropDirNetmeta",
    "_row"
  )

  prepared_hat_matrix <- list(
    colNames = colnames(h),
    colNamesNMAresults = nma_col_names,
    H = h,
    model = jsonlite::unbox(model_type),
    NMAresults = .PrepareComparisonsForCinema(contributions, model_type, outcome_measure, gemtc_results$mtcResults),
    rowNames = rownames(h),
    rowNamesNMAresults = rownames(h),
    sm = jsonlite::unbox(outcome_measure)
  )

  prepared_analysis <- list(
    active = list(
      pairwise = .PreparePairwiseForCinema(contributions, gemtc_results, anohe),
      networkHeterogeneity = list(
        tau2 = jsonlite::unbox(tau2),
        Qoverall = jsonlite::unbox(q_overall),
        Qheterogeneity = jsonlite::unbox(q_heterogeneity),
        Qinconsistency = jsonlite::unbox(q_inconsistency),
        I2 = jsonlite::unbox(i_squared)
      )
    ),
    inactive = list(),
    leagueTable = .PrepareLeagueTableForCinema(contributions, model_type, ranking_option),
    contributionMatrices = list(
      list(
        hatmatrix = prepared_hat_matrix,
        studycontributions = .PrepareStudyContibutionsForCinema(study_contributions, contributions$x$data)
      )
    )
  )

  # Rename 'active' and 'inactive' according to which analysis was done
  names(prepared_analysis)[names(prepared_analysis) == "active"] <- ifelse(
    is.null(gemtc_results), "frequentist", "bayesian"
  )
  names(prepared_analysis)[names(prepared_analysis) == "inactive"] <- ifelse(
    is.null(gemtc_results), "bayesian", "frequentist"
  )

  #Add the design-based decomposition of Cochrane's Q
  decomp <- netmeta::decomp.design(contributions$x)
  decomp_output <- switch(
    model_type,
    "fixed" = decomp$Q.decomp["Between designs", ],
    "random" = decomp$Q.inc.random
  )
  if (!is.na(decomp_output$pval) && decomp_output$df > 0) {
    names(decomp_output)[names(decomp_output) == "pval"] <- "pvalue"
    rownames(decomp_output) <- NULL
    prepared_analysis$frequentist$designByTreatment <- decomp_output
  }
  
  return(prepared_analysis)
}

#' Creates a data frame containing tau^2 and I^2 for pairwise comparisons.
#'
#' @param contributions Contributions from {netmeta}.
#' @param gemtc_results Output from gemtc, including `mtcResults` and `mtcNetwork` from the list `bayes_model()`.
#' @param anohe Data frame of pairwise and global heterogeneity statistics, created by `bayes_anohe()`.
#' @return Data frame with the columns `comparison`, `tau2` and `i2`.
#' @noRd
.PreparePairwiseForCinema <- function(contributions, gemtc_results, anohe) {
  if (is.null(gemtc_results)) {
    pairwise <- netmeta::netpairwise(contributions$x)
    return(
      data.frame(
        comparison = names(pairwise$tau2.w),
        tau2 = pairwise$tau2.w,
        I2 = pairwise$I2.w,
        row.names = NULL
      )
    )
  } else if (!is.null(anohe)) {
    pairwise_table <- data.frame(
      comparison = paste(anohe$t1, anohe$t2, sep = ":"),
      tau2 = NA,
      I2 = anohe$i2.cons
    )
    return(pairwise_table[pairwise_table$comparison != "Global:-", ])
  } else {
    return(NULL)
  }
}

#' Creates a data frame containing pairwise relative treatment effects.
#'
#' @param contributions Contributions from {netmeta}.
#' @param model_type Type of model: "fixed" or "random".
#' @param ranking_option "desirable" or "undesirable", referring to smaller treatment effects.
#' @return Data frame with the columns `comparison`, `tau2` and `i2`.
#' @noRd
.PrepareLeagueTableForCinema <- function(contributions, model_type, ranking_option) {
  league <- netmeta::netleague(
    contributions$x,
    random = (model_type == "random"),
    common = (model_type == "fixed"),
    digits = 2,
    seq = netmeta::netrank(
      contributions$x,
      small.values = ranking_option
    )
  )
  
  return(as.data.frame(league[[model_type]]))
}



#' Creates a list, each element of which is a named list containing the results of a comparison.
#' In the outer list there is one element per comparison. Each inner list contains results including
#' treatment effects, standard errors, confidence intervals, predictions intervals, and p-values,
#' for NMA effects, direct and indirect effects, and SIDE inconsistency factors. If there is no such
#' data (e.g. if there is no indirect evidence) then the list element does not appear.
#'
#' @param contributions Contributions from {netmeta}.
#' @param model_type Type of model: "fixed" or "random".
#' @param outcome_measure Outcome measure, one of: "OR", "RR", "RD", "MD", "SMD".
#' @param mtc_results Output from gemtc::mtc.run, as returned in the 'mtcResults' list element from baye().
#' If this parameter is NULL then the frequentist analysis results found in 'contributions' are used.
#' If it is not NULL then the Bayesian analysis results contained in this parameter are used. Defaults to NULL.
#' @return List of results with the described structure.
#' @noRd
.PrepareComparisonsForCinema <- function(contributions, model_type, outcome_measure, mtc_results = NULL) {
  if (model_type == "random") {
    comparisons <- names(contributions$x$prop.direct.random)
  } else if (model_type == "fixed") {
    comparisons <- names(contributions$x$prop.direct.common)
  } else {
    stop(glue::glue("Model type '{model_type}' is not supported. Please use 'random' or 'fixed'"))
  }


  prepared_analysis <- lapply(
    comparisons,
    function(comparison) {
      return(.PrepareComparisonForCinema(contributions$x, model_type, comparison, mtc_results))
    }
  )

  return(prepared_analysis)
}


#' Creates a list containing the results of a comparison. The elements are analysis results including
#' treatment effects, standard errors, confidence intervals, predictions intervals, and p-values, for
#' NMA effects, direct and indirect effects, and SIDE inconsistency factors. If there is no such data
#' (e.g. if there is no indirect evidence) then the list element does not appear.
#'
#' @param freq_results Results from a frequentist model as contained in contribution output from \CRANpkg{netmeta}.
#' @param model_type Type of model: "fixed" or "random".
#' @param comparison A comparison of the form <treatment1>:<treatment2>.
#' @param mtc_results Output from gemtc::mtc.run, as returned in the 'mtcResults' list element from baye().
#' If this parameter is NULL then the frequentist analysis results found in 'contributions' are used.
#' If it is not NULL then the Bayesian analysis results contained in this parameter are used. Defaults to NULL.
#' @return List of analysis results with the described structure.
#' @noRd
.PrepareComparisonForCinema <- function(freq_results, model_type, comparison, mtc_results = NULL) {
  if (model_type != "random" && model_type != "fixed") {
    stop(glue::glue("Model type '{model_type}' is not supported. Please use 'random' or 'fixed'"))
  }
  treatments <- stringr::str_extract(comparison, "^(.*?):(.*)$", c(1, 2))
  row <- treatments[1]
  col <- treatments[2]
  #Bayesian
  if (!is.null(mtc_results)) {
    gemtc_stats <- ExtractGemtcStats(mtc_results = mtc_results, treatments = treatments)
    nma_treatment_effect <- gemtc_stats["median"]
    se_treat_effect <- gemtc_stats["se"]
    lower_ci <- gemtc_stats["ci_lower"]
    upper_ci <- gemtc_stats["ci_upper"]
    if (model_type == "random") {
      lower_pi <- gemtc_stats["pi_lower"]
      upper_pi <- gemtc_stats["pi_upper"]
    } else if (model_type == "fixed") {
      #Use the frequentist random effects prediction interval
      lower_pi <- freq_results$lower.predict[row, col]
      upper_pi <- freq_results$upper.predict[row, col]
    }
    #Make sure the PI is not smaller than the CI
    lower_pi <- min(lower_pi, lower_ci)
    upper_pi <- max(upper_pi, upper_ci)
  #Frequentist
  } else {
    if (model_type == "random") {
      nma_treatment_effect <- freq_results$TE.random[row, col]
      se_treat_effect <- freq_results$seTE.random[row, col]
      lower_ci <- freq_results$lower.random[row, col]
      upper_ci <- freq_results$upper.random[row, col]
    } else if (model_type == "fixed") {
      nma_treatment_effect <- freq_results$TE.common[row, col]
      se_treat_effect <- freq_results$seTE.common[row, col]
      lower_ci <- freq_results$lower.common[row, col]
      upper_ci <- freq_results$upper.common[row, col]
    }
    #Use the random effects PI for the fixed effect model, as is done in CINeMA
    lower_pi <- freq_results$lower.predict[row, col]
    upper_pi <- freq_results$upper.predict[row, col]
  }

  if (model_type == "random") {
    direct <- freq_results$TE.direct.random[row, col]
    indirect <- freq_results$TE.indirect.random[row, col]

    direct_lower <- freq_results$lower.direct.random[row, col]
    direct_upper <- freq_results$upper.direct.random[row, col]
    indirect_lower <- freq_results$lower.indirect.random[row, col]
    indirect_upper <- freq_results$upper.indirect.random[row, col]

    sideif <- .CalculateSideif(direct, indirect, direct_lower, direct_upper, indirect_lower, indirect_upper)

    prepared_comparison <- list(
      "Direct" = jsonlite::unbox(direct),
      "DirectL" = jsonlite::unbox(direct_lower),
      "DirectU" = jsonlite::unbox(direct_upper),
      "Indirect" = jsonlite::unbox(indirect),
      "IndirectL" = jsonlite::unbox(indirect_lower),
      "IndirectU" = jsonlite::unbox(indirect_upper),
      "SideIF" = jsonlite::unbox(sideif$sideif),
      "SideIFlower" = jsonlite::unbox(sideif$sideif_lower),
      "SideIFupper" = jsonlite::unbox(sideif$sideif_upper),
      "SideZ" = jsonlite::unbox(sideif$sideif_z),
      "SidePvalue" = jsonlite::unbox(sideif$sideif_pval),
      "PropDir" = jsonlite::unbox(freq_results$prop.direct.random[comparison]),
      "NMA treatment effect" = jsonlite::unbox(nma_treatment_effect),
      "se treat effect" = jsonlite::unbox(se_treat_effect),
      "lower CI" = jsonlite::unbox(lower_ci),
      "upper CI" = jsonlite::unbox(upper_ci),
      "lower PrI" = jsonlite::unbox(lower_pi),
      "upper PrI" = jsonlite::unbox(upper_pi),
      "PropDirNetmeta" = jsonlite::unbox(freq_results$prop.direct.random[comparison]),
      "_row" = jsonlite::unbox(comparison)
    )
  } else if (model_type == "fixed") {
    direct <- freq_results$TE.direct.common[row, col]
    indirect <- freq_results$TE.indirect.common[row, col]

    direct_lower <- freq_results$lower.direct.common[row, col]
    direct_upper <- freq_results$upper.direct.common[row, col]
    indirect_lower <- freq_results$lower.indirect.common[row, col]
    indirect_upper <- freq_results$upper.indirect.common[row, col]

    sideif <- .CalculateSideif(direct, indirect, direct_lower, direct_upper, indirect_lower, indirect_upper)

    prepared_comparison <- list(
      "Direct" = jsonlite::unbox(direct),
      "DirectL" = jsonlite::unbox(direct_lower),
      "DirectU" = jsonlite::unbox(direct_upper),
      "Indirect" = jsonlite::unbox(indirect),
      "IndirectL" = jsonlite::unbox(indirect_lower),
      "IndirectU" = jsonlite::unbox(indirect_upper),
      "SideIF" = jsonlite::unbox(sideif$sideif),
      "SideIFlower" = jsonlite::unbox(sideif$sideif_lower),
      "SideIFupper" = jsonlite::unbox(sideif$sideif_upper),
      "SideZ" = jsonlite::unbox(sideif$sideif_z),
      "SidePvalue" = jsonlite::unbox(sideif$sideif_pval),
      "PropDir" = jsonlite::unbox(freq_results$prop.direct.common[comparison]),
      "NMA treatment effect" = jsonlite::unbox(nma_treatment_effect),
      "se treat effect" = jsonlite::unbox(se_treat_effect),
      "lower CI" = jsonlite::unbox(lower_ci),
      "upper CI" = jsonlite::unbox(upper_ci),
      "lower PrI" = jsonlite::unbox(lower_pi),
      "upper PrI" = jsonlite::unbox(upper_pi),
      "PropDirNetmeta" = jsonlite::unbox(freq_results$prop.direct.common[comparison]),
      "_row" = jsonlite::unbox(comparison)
    )
  }

  return(prepared_comparison[!is.na(prepared_comparison)])
}


#' Creates a named list containing SIDE inconsistency factor results for a comparison.
#' The results are point estimate, confidence interval limits, Z-value and p-value.
#'
#' @param direct Direct treatment effect estimate.
#' @param indirect Indirect treatment effect estimate.
#' @param direct_lower Lower 95% CI limit of direct treatment effect.
#' @param direct_upper Upper 95% CI limit of direct treatment effect.
#' @param indirect_lower Lower 95% CI limit of indirect treatment effect.
#' @param indirect_upper Upper 95% CI limit of indirect treatment effect.
#' @return List of SIDE IF results with the described structure.
#' @noRd
.CalculateSideif <- function(direct, indirect, direct_lower, direct_upper, indirect_lower, indirect_upper) {
  direct_se <- (direct_upper - direct_lower) / (2 * 1.96)
  indirect_se <- (indirect_upper - indirect_lower) / (2 * 1.96)

  sideif <- direct - indirect
  sideif_se <- sqrt((direct_se * direct_se) + (indirect_se * indirect_se))
  sideif_lower <- sideif - sideif_se * 1.96
  sideif_upper <- sideif + sideif_se * 1.96

  sideif_z <- sideif / sideif_se
  sideif_pval <- 2 * stats::pnorm(q = -abs(sideif), mean = 0, sd = sideif_se)

  return(
    list(
      sideif = sideif,
      sideif_lower = sideif_lower,
      sideif_upper = sideif_upper,
      sideif_z = sideif_z,
      sideif_pval = sideif_pval
    )
  )
}


#' Extract the analysis statistics required for CINeMA from GEMTC output.
#' This includes simulating a predictive distribution in order to get a prediction interval, which is not done in GEMTC.
#'
#' @param mtc_results Model results from gemtc::mtc.run().
#' @param treatments Vector of two treatments
#' @return Named vector with names 'median', 'se', 'ci_lower', 'ci_upper', 'pi_lower', and 'pi_upper'.
#' @noRd
ExtractGemtcStats <- function(mtc_results, treatments) {
  #Put the treatment names in gemtc format
  gemtc_treatments <- glue::glue("d.{treatments[1]}.{treatments[2]}")
  mcmc_rel_eff <- gemtc::relative.effect(
    mtc_results,
    t1 = treatments[1],
    t2 = treatments[2]
  )
  mcmc_summary <- summary(mcmc_rel_eff)
  quantiles <- mcmc_summary$summaries$quantiles

  if (is.element("sd.d", colnames(mtc_results[[1]][[1]]))) {
    effects <- "random"
  } else {
    effects <- "fixed"
  }

  #All medians, CIs and PIs are negated to match the frequentist model
  if (effects == "fixed") {
    median <- -unname(quantiles["50%"])
    se <- unname(mcmc_summary$summaries$statistics["SD"])
    ci_lower <- -unname(quantiles["97.5%"])
    ci_upper <- -unname(quantiles["2.5%"])
  } else if (effects == "random") {
    median <- -quantiles[gemtc_treatments, "50%"]
    se <- mcmc_summary$summaries$statistics[gemtc_treatments, "SD"]
    ci_lower <- -quantiles[gemtc_treatments, "97.5%"]
    ci_upper <- -quantiles[gemtc_treatments, "2.5%"]
  }

  if (effects == "fixed") {
    pi_lower <- ci_lower
    pi_upper <- ci_upper
  } else if (effects == "random") {
    # Simulate a predictive distribution manually, using the treatment effect and
    # heterogeneity standard deviation at each iteration. Do this once for each
    # chain (of which there are always 4).
    n_iterations <- length(mcmc_rel_eff$samples[[1]][, 1])
    prediction_samples <- lapply(
      X = 1:4,
      FUN = function(chain) {
        matrix(
          stats::rnorm(
            n = n_iterations,
            mean = mcmc_rel_eff$samples[[chain]][, gemtc_treatments],
            sd = mcmc_rel_eff$samples[[chain]][, "sd.d"]
          ),
          dimnames = list(NULL, "prediction")
        )
      }
    )

    pi_lower <- -MCMCvis::MCMCsummary(prediction_samples)[, "97.5%"]
    pi_upper <- -MCMCvis::MCMCsummary(prediction_samples)[, "2.5%"]
    #Make sure the PIs are not smaller than the CIs
    pi_lower <- min(pi_lower, ci_lower)
    pi_upper <- max(pi_upper, ci_upper)
  }

  return(c(median = median, se = se, ci_lower =  ci_lower, ci_upper = ci_upper, pi_lower = pi_lower, pi_upper = pi_upper))
}

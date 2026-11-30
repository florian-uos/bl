#' bl_get_best_and_least_R2
#'
#' @description A function to get marginal and conditional R2 values of the best
#'   and least model within a specified AICc delta from a dredge selection table
#'   (by MuMIn package). Supports lme4 (merMod), glmmTMB and nlme (lme) models.
#'
#' @param dredge_object A dredge object from MuMIn package
#' @param AICc_delta numeric. Determines the least model to be considered for R2
#'   calculation (in case of using this with averaged models, should be the same
#'   value as "subset = delta < x" in "MuMIn::model.avg").
#'
#' @return data.frame with the R2 range (conditional / marginal, or marginal only
#'   if conditional R2 is not meaningful or not available)
#'
#' @examples
#' # load packages
#' library(MuMIn)
#' library(lme4)
#' # calculate global model with all independent variables
#' global_model <- lmer(mpg ~ hp + drat + (1 | cyl), data = mtcars)
#'
#' # set na.action for dredge
#' options(na.action = na.fail)
#'
#' # perform dredge on global model
#' cars_dredge <- dredge(global_model)
#'
#' # get conditional and marginal R2 value range
#' bl_get_best_and_least_R2(cars_dredge, AICc_delta = 2)
#'
#' @export
bl_get_best_and_least_R2 <- function(dredge_object, AICc_delta = NA) {

    if (is.na(AICc_delta)) {
        cli::cli_abort("{.arg AICc_delta} must be set.")
    }

    # number of models within AICc_delta (dredge table is sorted by AICc)
    n_models <- sum(dredge_object$delta <= AICc_delta, na.rm = TRUE)
    if (n_models == 0) {
        cli::cli_abort("No models found with delta <= {AICc_delta}.")
    }

    # call MuMIn::get.models() only once (computational power, duplicate warnings)
    models_in_delta <- eval(bquote(
        MuMIn::get.models(dredge_object, subset = seq_len(.(n_models)))
    ))
    best_model  <- models_in_delta[[1]]
    least_model <- models_in_delta[[length(models_in_delta)]]

    # singularity check (class-dependent, see helper below)
    sing_best  <- bl_is_singular_model(best_model)
    sing_least <- bl_is_singular_model(least_model)

    if (is.na(sing_best) || is.na(sing_least)) {
        cli::cli_alert_warning(
            "Singularity could not be determined for best and/or least model. Reporting marginal R2 only."
        )
        marginal_only <- TRUE
    } else if (sing_best && sing_least) {
        cli::cli_alert_warning(
            "Best and least model are both (almost) singular. Conditional R2 makes no sense, only marginal R2 is reported."
        )
        marginal_only <- TRUE
    } else if (sing_best || sing_least) {
        cli::cli_alert_warning(
            "One of best/least model is (almost) singular. Reporting marginal R2 only for comparability."
        )
        marginal_only <- TRUE
    } else {
        marginal_only <- FALSE
    }

    # R2 calculation
    if (marginal_only) {
        R2best  <- bl_safe_r2(best_model,  singular = TRUE)
        R2least <- bl_safe_r2(least_model, singular = TRUE)
    } else {
        R2best  <- bl_safe_r2(best_model,  singular = FALSE)
        R2least <- bl_safe_r2(least_model, singular = FALSE)
    }

    r2_marg_best  <- extract_r2(R2best,  "R2_marginal")
    r2_marg_least <- extract_r2(R2least, "R2_marginal")
    r2_cond_best  <- extract_r2(R2best,  "R2_conditional")
    r2_cond_least <- extract_r2(R2least, "R2_conditional")

    # conditional R2 can be NA (e.g. for some glmmTMB/lme fits) -> fall back
    cond_available <- !marginal_only &&
        all(is.finite(c(r2_cond_best, r2_cond_least)))

    if (!marginal_only && !cond_available) {
        cli::cli_alert_warning(
            "Conditional R2 not available for best and/or least model. Reporting marginal R2 only."
        )
    }

    if (cond_available) {
        R2_output <- data.frame(
            "R2_Conditional / R2_marginal" = paste0(
                bl_range_string(r2_cond_best, r2_cond_least),
                " / ",
                bl_range_string(r2_marg_best, r2_marg_least)
            ),
            check.names = FALSE
        )
    } else {
        R2_output <- data.frame(
            R2_marginal = bl_range_string(r2_marg_best, r2_marg_least)
        )
    }

    return(R2_output)
}


# ---- internal helpers --------------------------------------------------------

#' Class-dependent singularity check (TRUE / FALSE / NA = undetermined)
#' @noRd
bl_is_singular_model <- function(model) {
    tryCatch({
        if (inherits(model, "merMod")) {
            lme4::isSingular(model)
        } else if (inherits(model, "glmmTMB")) {
            if (!requireNamespace("performance", quietly = TRUE))
                stop("Package 'performance' is needed for glmmTMB models.")
            performance::check_singularity(model)
        } else if (inherits(model, "lme")) {
            # nlme: no formal test; failure of intervals() for the var-cov
            # components is used as a hint for singularity (heuristic)
            res <- tryCatch(
                nlme::intervals(model, which = "var-cov"),
                error = function(e) NULL
            )
            is.null(res)
        } else {
            cli::cli_alert_warning(
                "Model class not supported: {.cls {class(model)}}"
            )
            NA
        }
    }, error = function(e) {
        cli::cli_alert_warning("Singularity check failed: {conditionMessage(e)}")
        NA
    })
}

#' R2 via performance; tolerance = NULL for singular models (as before).
#' Returns NULL if the calculation fails.
#' @noRd
bl_safe_r2 <- function(model, singular = FALSE) {
    tryCatch({
        if (singular) {
            performance::r2_nakagawa(model, tolerance = NULL)
        } else {
            performance::r2(model)
        }
    }, error = function(e) {
        cli::cli_alert_warning("R2 calculation failed: {conditionMessage(e)}")
        NULL
    })
}

#' Safely extract R2 values regardless of whether r2() returns a list or named vector
#' @noRd
extract_r2 <- function(r2_obj, component) {
    if (is.null(r2_obj)) return(NA_real_)
    val <- if (is.list(r2_obj)) r2_obj[[component]] else r2_obj[component]
    if (is.null(val)) NA_real_ else unname(as.numeric(val))
}

#' "min-max" string, rounded to 2 digits
#' @noRd
bl_range_string <- function(a, b) {
    paste0(round(min(a, b), 2), "-", round(max(a, b), 2))
}

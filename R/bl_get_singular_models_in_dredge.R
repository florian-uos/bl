#' bl_get_singular_models_in_dredge
#'
#' @description bl function that shows all models that suffer from singularity
#'   in a dredge object. Supports lme4 (merMod), glmmTMB and nlme (lme) models.
#'
#' @param dredge_object a dredge object (from MuMIn package)
#' @param AICc_delta all models with delta <= AICc_delta are considered.
#'   If NA, all models (up to max_number_of_models) are considered.
#' @param max_number_of_models maximum n of models that are considered. If there
#'   are more models with delta <= AICc_delta, the n top-ranked models are used.
#'
#' @return data.frame with model_name, model_class and is_singular
#'   (NA = could not be determined)
#'
#' @examples
#' \dontrun{
#' options(na.action = "na.fail")
#' fm <- glmmTMB::glmmTMB(y ~ x1 + x2 + (1 | g), data = d)
#' dr <- MuMIn::dredge(fm)
#' bl_get_singular_models_in_dredge(dr, AICc_delta = 4)
#' }
#'
#' @export
bl_get_singular_models_in_dredge <- function(dredge_object,
                                             AICc_delta = NA,
                                             max_number_of_models = 10) {

    n_total <- nrow(dredge_object)

    if (is.na(AICc_delta)) {
        n_considered <- min(max_number_of_models, n_total)

        if (interactive()) {
            cli::cli_text(cli::col_green(
                "No AICc_delta set. Considering the top ", n_considered, " models. Proceed?"
            ))
            answer <- ""
            prompt <- cli::col_blue("Type 'y' to proceed, or 'n' to cancel: ")
            while (!(answer %in% c("y", "n"))) {
                answer <- readline(prompt)
                if (!(answer %in% c("y", "n"))) {
                    prompt <- cli::col_blue("Invalid input. Please type 'y' for yes or 'n' for no: ")
                }
            }
            if (answer == "n") {
                cli::cli_text(cli::col_blue("Operation canceled by user."))
                return(invisible(NULL))
            }
            cli::cli_text("Proceeding with the operation...")
        } else {
            cli::cli_text(cli::col_green(
                "No AICc_delta set. Considering the top ", n_considered, " models."
            ))
        }
        n_models <- n_total
    } else {
        n_models <- sum(dredge_object$delta <= AICc_delta, na.rm = TRUE)
    }
    n_models <- min(n_models, max_number_of_models, n_total)

    if (n_models == 0) {
        cli::cli_alert_warning("No models found with delta <= {AICc_delta}.")
        return(invisible(NULL))
    }

    # --- refit models (get.models)
    model_subset <- eval(bquote(
        MuMIn::get.models(dredge_object, subset = seq_len(.(n_models)))
    ))

    # --- check singularity depending on model class
    singularity <- data.frame(
        model_name       = paste0("Model_", names(model_subset)),
        model_class      = vapply(model_subset, function(m) class(m)[1], character(1)),
        is_singular      = vapply(model_subset, bl_is_singular_model, logical(1)),
        row.names        = NULL,
        stringsAsFactors = FALSE
    )

    if (any(singularity$model_class == "lme")) {
        cli::cli_alert_info(paste0(
            "For {.cls lme} models, {.field is_singular} is based on whether ",
            "{.fn nlme::intervals} can be computed for the var-cov components ",
            "(heuristic, not a formal test)."
        ))
    }

    singularity
}

.rs_vars <- c("age", "immunocompromised", "mv_hours", "diagnosis", "cns_dysfunction",
              "nonpulmonary_infection", "neuromuscular_blockade", "nitric_oxide",
              "bicarbonate_infusion", "cardiac_arrest", "paco2", "pip")
.rs_alias <- c(age_years = "age", immunocompromised_status = "immunocompromised",
               immunosuppressed = "immunocompromised",
               mv_duration_hours = "mv_hours", ventilation_hours = "mv_hours",
               mechanical_ventilation_hours = "mv_hours",
               diagnosis_group = "diagnosis", diagnosis_category = "diagnosis",
               cns = "cns_dysfunction", acute_infection_non_pulm = "nonpulmonary_infection",
               acute_associated_infection = "nonpulmonary_infection",
               nonpulmonary_infection_acute = "nonpulmonary_infection",
               nmb = "neuromuscular_blockade", neuromuscular_blockers = "neuromuscular_blockade",
               nitric_oxide_use = "nitric_oxide", ino = "nitric_oxide",
               bicarbonate = "bicarbonate_infusion", bicarbonate_use = "bicarbonate_infusion",
               arrest = "cardiac_arrest", paco2_mmhg = "paco2", pip_cmh2o = "pip",
               peak_inspiratory_pressure = "pip")

#' RESP score (ModelsCloud entry point)
#' @param ... The input fields as named arguments, or one unnamed list.
#' @param model_input Named list of inputs; see [resp_score()].
#' @return See [resp_score()]; inputs echoed under `input`.
#' @export
model_run <- function(..., model_input = NULL) {
  dots <- list(...)
  if (is.null(model_input) && length(dots) == 1L && is.null(names(dots)) && is.list(dots[[1]])) {
    model_input <- dots[[1]]
    dots <- list()
  }
  args <- .rs_normalize(model_input, dots, .rs_vars, .rs_alias)
  if (is.null(args)) stop("No input supplied.", call. = FALSE)
  missing <- setdiff(.rs_vars, names(args))
  if (length(missing))
    stop("Missing input(s): ", paste(missing, collapse = ", "),
         ". All 12 inputs are required: the score defines no rule for missing values.",
         call. = FALSE)
  res <- do.call(resp_score, args[.rs_vars])
  c(list(model = paste("RESP score (Schmidt et al., American Journal of Respiratory and",
                       "Critical Care Medicine 2014)"),
         outcome = "Survival to hospital discharge",
         population = "Adults receiving ECMO for severe acute respiratory failure, scored at ECMO initiation",
         output_type = paste("Integer score (-22 to 15) and risk class; the class's observed",
                             "hospital survival, not an individual probability")),
    res,
    list(notes = list(
      paste("Peak inspiratory pressure, as in the score. The external validation substituted",
            "plateau pressure above 30 cmH2O; that substitution is not applied here."),
      "Only one diagnosis group can be chosen."),
      input = args[.rs_vars]))
}

#' Example inputs
#' @param n Optional number of rows.
#' @param ... Ignored.
#' @export
get_sample_input <- function(n = NULL, ...) {
  rows <- list(
    get_default_input(),
    list(age = 55, immunocompromised = FALSE, mv_hours = 72, diagnosis = "bacterial_pneumonia",
         cns_dysfunction = FALSE, nonpulmonary_infection = FALSE, neuromuscular_blockade = FALSE,
         nitric_oxide = TRUE, bicarbonate_infusion = FALSE, cardiac_arrest = FALSE, paco2 = 78,
         pip = 36),
    list(age = 63, immunocompromised = TRUE, mv_hours = 216,
         diagnosis = "other_acute_respiratory", cns_dysfunction = FALSE,
         nonpulmonary_infection = TRUE, neuromuscular_blockade = TRUE, nitric_oxide = FALSE,
         bicarbonate_infusion = TRUE, cardiac_arrest = FALSE, paco2 = 70, pip = 44))
  if (!is.null(n)) rows <- utils::head(rows, n)
  rows
}

#' Default input (a synthetic patient with viral pneumonia)
#' @param ... Ignored.
#' @export
get_default_input <- function(...) {
  list(age = 38, immunocompromised = FALSE, mv_hours = 30, diagnosis = "viral_pneumonia",
       cns_dysfunction = FALSE, nonpulmonary_infection = FALSE, neuromuscular_blockade = TRUE,
       nitric_oxide = FALSE, bicarbonate_infusion = FALSE, cardiac_arrest = FALSE, paco2 = 62,
       pip = 34)
}

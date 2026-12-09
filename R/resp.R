# RESP score (Schmidt et al., Am J Respir Crit Care Med 2014;189:1374-1382, Table 3
# "The RESP score at ECMO initiation"):
#   Age 18-49 0, 50-59 -2, >=60 -3
#   Immunocompromised status -2
#   Mechanical ventilation before ECMO <48 h +3, 48 h to 7 d +1, >7 d 0
#   Acute respiratory diagnosis group (select only one): viral pneumonia +3,
#     bacterial pneumonia +3, asthma +11, trauma and burn +3, aspiration
#     pneumonitis +5, other acute respiratory diagnoses +1, nonrespiratory and
#     chronic respiratory diagnoses 0
#   CNS dysfunction -7; acute associated (nonpulmonary) infection -3
#   Neuromuscular blockade before ECMO +1; nitric oxide -1; bicarbonate infusion -2;
#   cardiac arrest -2
#   PaCO2 >=75 mmHg -1; peak inspiratory pressure >=42 cmH2O -1
#   Total -22 to 15.
# Hospital survival by risk class (Table 3; class sizes from Figure 1A):
#   >=6 I 92% (n 164), 3-5 II 76% (563), -1 to 2 III 57% (1033),
#   -5 to -2 IV 33% (449), <=-6 V 18% (146).

.rs_dx_points <- c(viral_pneumonia = 3, bacterial_pneumonia = 3, asthma = 11, trauma_burn = 3,
                   aspiration_pneumonitis = 5, other_acute_respiratory = 1,
                   nonrespiratory_or_chronic_respiratory = 0)

.rs_dx_alias <- c(viral = "viral_pneumonia", bacterial = "bacterial_pneumonia",
                  trauma = "trauma_burn", burn = "trauma_burn", trauma_and_burn = "trauma_burn",
                  aspiration = "aspiration_pneumonitis", aspiration_pneumonia = "aspiration_pneumonitis",
                  other_acute = "other_acute_respiratory",
                  other_acute_respiratory_diagnosis = "other_acute_respiratory",
                  other_acute_respiratory_diagnoses = "other_acute_respiratory",
                  nonrespiratory = "nonrespiratory_or_chronic_respiratory",
                  non_respiratory = "nonrespiratory_or_chronic_respiratory",
                  chronic_respiratory = "nonrespiratory_or_chronic_respiratory",
                  nonrespiratory_and_chronic_respiratory = "nonrespiratory_or_chronic_respiratory")

.rs_classes <- list(
  I = list(scores = "6 to 15", survival = 92, n = 164),
  II = list(scores = "3 to 5", survival = 76, n = 563),
  III = list(scores = "-1 to 2", survival = 57, n = 1033),
  IV = list(scores = "-5 to -2", survival = 33, n = 449),
  V = list(scores = "-22 to -6", survival = 18, n = 146))

.rs_number <- function(x, name, lo, hi, hint = "") {
  if (is.list(x)) x <- unlist(x)
  if (length(x) != 1L) stop(name, " must be a single number.", call. = FALSE)
  if (is.character(x)) {
    v <- suppressWarnings(as.numeric(trimws(x)))
    if (is.na(v)) stop(name, " must be a number (use '.' as the decimal mark); got '", x, "'.",
                       call. = FALSE)
    x <- v
  }
  if (is.logical(x) || !is.numeric(x) || is.na(x) || !is.finite(x))
    stop(name, " must be a finite number.", call. = FALSE)
  if (x < lo || x > hi)
    stop(name, " must be between ", lo, " and ", hi, "; got ", x, ".", hint, call. = FALSE)
  as.numeric(x)
}

.rs_flag <- function(x, name) {
  if (is.list(x)) x <- unlist(x)
  if (length(x) != 1L) stop(name, " must be a single true/false value.", call. = FALSE)
  if (is.logical(x) && !is.na(x)) return(x)
  if (is.numeric(x) && x %in% c(0, 1)) return(x == 1)
  if (is.character(x)) {
    s <- tolower(trimws(x))
    if (s %in% c("true", "yes", "y", "1")) return(TRUE)
    if (s %in% c("false", "no", "n", "0")) return(FALSE)
  }
  stop(name, " must be true or false; got '", format(x), "'.", call. = FALSE)
}

.rs_diagnosis <- function(x) {
  if (is.list(x)) x <- unlist(x)
  if (length(x) != 1L || !is.character(x))
    stop("diagnosis must be one text value (the score allows only one diagnosis group).",
         call. = FALSE)
  s <- gsub("[ /-]+", "_", tolower(trimws(x)))
  if (s %in% names(.rs_dx_alias)) s <- .rs_dx_alias[[s]]
  if (!s %in% names(.rs_dx_points))
    stop("diagnosis must be one of: ", paste(names(.rs_dx_points), collapse = ", "),
         "; got '", x, "'. Use other_acute_respiratory (+1) for another acute respiratory ",
         "diagnosis, and nonrespiratory_or_chronic_respiratory (0) otherwise.", call. = FALSE)
  s
}

#' RESP score (Respiratory ECMO Survival Prediction)
#'
#' Integer score for hospital survival in adults receiving ECMO for severe
#' acute respiratory failure (Schmidt et al., Am J Respir Crit Care Med 2014,
#' Table 3), with the risk class and the hospital survival observed in that
#' class in the derivation cohort (2,355 patients in the ELSO registry,
#' 2000-2012). The survival is an observed class rate, not an individual
#' probability.
#'
#' @param age Age, years (18 or over).
#' @param immunocompromised Haematological malignancy, solid tumour, solid
#'   organ transplantation, HIV or cirrhosis (true/false).
#' @param mv_hours Hours of mechanical ventilation before ECMO (7 days = 168).
#' @param diagnosis One acute respiratory diagnosis group: `viral_pneumonia`,
#'   `bacterial_pneumonia`, `asthma`, `trauma_burn`, `aspiration_pneumonitis`,
#'   `other_acute_respiratory` or `nonrespiratory_or_chronic_respiratory`.
#' @param cns_dysfunction Neurotrauma, stroke, encephalopathy, cerebral
#'   embolism, or seizure and epileptic syndromes (true/false).
#' @param nonpulmonary_infection Acute associated bacterial, viral, parasitic or
#'   fungal infection not involving the lung (true/false).
#' @param neuromuscular_blockade,nitric_oxide,bicarbonate_infusion,cardiac_arrest
#'   Before ECMO (true/false).
#' @param paco2 PaCO2, mmHg.
#' @param pip Peak inspiratory pressure, cmH2O.
#' @return A list with `score` (-22 to 15), `points`, `risk_class` and the
#'   class's observed hospital survival.
#' @export
resp_score <- function(age, immunocompromised, mv_hours, diagnosis, cns_dysfunction,
                       nonpulmonary_infection, neuromuscular_blockade, nitric_oxide,
                       bicarbonate_infusion, cardiac_arrest, paco2, pip) {
  age <- .rs_number(age, "age", 18, 110,
                    " The RESP score was developed in adults (18 or over).")
  immunocompromised <- .rs_flag(immunocompromised, "immunocompromised")
  mv_hours <- .rs_number(mv_hours, "mv_hours", 0, 8760,
                         " Give hours of ventilation before ECMO (7 days = 168).")
  dx <- .rs_diagnosis(diagnosis)
  cns_dysfunction <- .rs_flag(cns_dysfunction, "cns_dysfunction")
  nonpulmonary_infection <- .rs_flag(nonpulmonary_infection, "nonpulmonary_infection")
  neuromuscular_blockade <- .rs_flag(neuromuscular_blockade, "neuromuscular_blockade")
  nitric_oxide <- .rs_flag(nitric_oxide, "nitric_oxide")
  bicarbonate_infusion <- .rs_flag(bicarbonate_infusion, "bicarbonate_infusion")
  cardiac_arrest <- .rs_flag(cardiac_arrest, "cardiac_arrest")
  paco2 <- .rs_number(paco2, "paco2", 5, 300, " Give PaCO2 in mmHg (10 kPa = 75 mmHg).")
  pip <- .rs_number(pip, "pip", 1, 100, " Give peak inspiratory pressure in cmH2O.")

  a <- floor(age)  # bands in completed years
  pts <- c(age = if (a <= 49) 0 else if (a <= 59) -2 else -3,
           immunocompromised = if (immunocompromised) -2 else 0,
           mechanical_ventilation = if (mv_hours < 48) 3 else if (mv_hours <= 168) 1 else 0,
           diagnosis = .rs_dx_points[[dx]],
           cns_dysfunction = if (cns_dysfunction) -7 else 0,
           nonpulmonary_infection = if (nonpulmonary_infection) -3 else 0,
           neuromuscular_blockade = if (neuromuscular_blockade) 1 else 0,
           nitric_oxide = if (nitric_oxide) -1 else 0,
           bicarbonate_infusion = if (bicarbonate_infusion) -2 else 0,
           cardiac_arrest = if (cardiac_arrest) -2 else 0,
           paco2 = if (paco2 >= 75) -1 else 0,
           pip = if (pip >= 42) -1 else 0)
  score <- sum(pts)
  cls <- if (score >= 6) "I" else if (score >= 3) "II" else if (score >= -1) "III" else
    if (score >= -5) "IV" else "V"
  k <- .rs_classes[[cls]]
  list(
    score = score,
    points = as.list(pts),
    diagnosis_used = dx,
    risk_class = cls,
    risk_class_scores = k$scores,
    observed_hospital_survival_percent = k$survival,
    risk_class_n_derivation = k$n,
    survival_label = paste("Hospital survival observed in this risk class in the derivation",
                           "cohort (ELSO registry 2000-2012, Schmidt et al. 2014, Table 3):",
                           "a class rate, not an individual probability."))
}

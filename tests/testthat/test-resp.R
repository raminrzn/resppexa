cases <- jsonlite::fromJSON(test_path("resp_reference_cases.json"), simplifyVector = FALSE)

test_that("1,220 independent reference cases (boundaries, every diagnosis x flag combination, random)", {
  expect_length(cases, 1220)
  for (r in cases) {
    o <- do.call(resp_score, r$input)
    info <- paste(r$id, jsonlite::toJSON(r$input, auto_unbox = TRUE))
    expect_identical(o$score, as.numeric(r$score), info = info)
    expect_identical(o$risk_class, r$risk_class, info = info)
    expect_identical(o$observed_hospital_survival_percent, as.numeric(r$survival_percent),
                     info = info)
  }
})

base <- list(age = 45, immunocompromised = FALSE, mv_hours = 200,
             diagnosis = "nonrespiratory_or_chronic_respiratory", cns_dysfunction = FALSE,
             nonpulmonary_infection = FALSE, neuromuscular_blockade = FALSE, nitric_oxide = FALSE,
             bicarbonate_infusion = FALSE, cardiac_arrest = FALSE, paco2 = 50, pip = 30)
run <- function(...) do.call(resp_score, utils::modifyList(base, list(...)))$score

test_that("Table 3 points", {
  expect_identical(run(), 0)
  expect_identical(run(immunocompromised = TRUE), -2)
  for (d in c("viral_pneumonia", "bacterial_pneumonia", "trauma_burn"))
    expect_identical(run(diagnosis = d), 3)
  expect_identical(run(diagnosis = "asthma"), 11)
  expect_identical(run(diagnosis = "aspiration_pneumonitis"), 5)
  expect_identical(run(diagnosis = "other_acute_respiratory"), 1)
  expect_identical(run(cns_dysfunction = TRUE), -7)
  expect_identical(run(nonpulmonary_infection = TRUE), -3)
  expect_identical(run(neuromuscular_blockade = TRUE), 1)
  expect_identical(run(nitric_oxide = TRUE), -1)
  expect_identical(run(bicarbonate_infusion = TRUE), -2)
  expect_identical(run(cardiac_arrest = TRUE), -2)
  expect_identical(run(paco2 = 75), -1)
  expect_identical(run(pip = 42), -1)
})

test_that("band boundaries", {
  expect_identical(run(age = 49.9), 0)       # completed years
  expect_identical(run(age = 50), -2)
  expect_identical(run(age = 59.9), -2)
  expect_identical(run(age = 60), -3)
  expect_identical(run(mv_hours = 47.9), 3)
  expect_identical(run(mv_hours = 48), 1)
  expect_identical(run(mv_hours = 168), 1)   # "48 h to 7 d"
  expect_identical(run(mv_hours = 168.1), 0) # "> 7 d"
  expect_identical(run(paco2 = 74.9), 0)
  expect_identical(run(pip = 41.9), 0)
})

test_that("range -22 to 15 and risk classes", {
  hi <- run(age = 30, mv_hours = 10, diagnosis = "asthma", neuromuscular_blockade = TRUE)
  lo <- run(age = 70, immunocompromised = TRUE, cns_dysfunction = TRUE,
            nonpulmonary_infection = TRUE, nitric_oxide = TRUE, bicarbonate_infusion = TRUE,
            cardiac_arrest = TRUE, paco2 = 80, pip = 45)
  expect_identical(c(hi, lo), c(15, -22))
  cls <- function(...) do.call(resp_score, utils::modifyList(base, list(...)))$risk_class
  expect_identical(cls(diagnosis = "aspiration_pneumonitis", neuromuscular_blockade = TRUE), "I")  # 6
  expect_identical(cls(diagnosis = "aspiration_pneumonitis"), "II")                           # 5
  expect_identical(cls(diagnosis = "viral_pneumonia"), "II")                                  # 3
  expect_identical(cls(diagnosis = "other_acute_respiratory", neuromuscular_blockade = TRUE), "III")  # 2
  expect_identical(cls(nitric_oxide = TRUE), "III")                                           # -1
  expect_identical(cls(immunocompromised = TRUE), "IV")                                       # -2
  expect_identical(cls(nonpulmonary_infection = TRUE, cardiac_arrest = TRUE), "IV")           # -5
  expect_identical(cls(nonpulmonary_infection = TRUE, cardiac_arrest = TRUE, pip = 42), "V")  # -6
})

test_that("examples carry the published class survival", {
  ex <- lapply(get_sample_input(), function(x) model_run(model_input = x))
  expect_identical(vapply(ex, function(o) o$score, numeric(1)), c(7, 0, -9))
  expect_identical(vapply(ex, function(o) o$risk_class, ""), c("I", "III", "V"))
  expect_identical(vapply(ex, function(o) o$observed_hospital_survival_percent, numeric(1)),
                   c(92, 57, 18))
  expect_identical(vapply(ex, function(o) o$risk_class_n_derivation, numeric(1)),
                   c(164, 1033, 146))
})

test_that("diagnosis spellings, aliases and calling styles", {
  expect_identical(resp_score(40, FALSE, 30, "Viral pneumonia", FALSE, FALSE, FALSE, FALSE,
                              FALSE, FALSE, 50, 30)$diagnosis_used, "viral_pneumonia")
  expect_identical(resp_score(40, FALSE, 30, "trauma/burn", FALSE, FALSE, FALSE, FALSE,
                              FALSE, FALSE, 50, 30)$diagnosis_used, "trauma_burn")
  expect_identical(resp_score(40, FALSE, 30, "chronic respiratory", FALSE, FALSE, FALSE, FALSE,
                              FALSE, FALSE, 50, 30)$score, 3)
  ref <- model_run(model_input = get_default_input())$score
  d <- get_default_input()
  expect_identical(do.call(model_run, d)$score, ref)
  expect_identical(model_run(d)$score, ref)
  alt <- d
  names(alt)[names(alt) == "mv_hours"] <- "mv_duration_hours"
  names(alt)[names(alt) == "paco2"] <- "paco2_mmhg"
  names(alt)[names(alt) == "nonpulmonary_infection"] <- "acute_infection_non_pulm"
  alt$neuromuscular_blockade <- 1
  alt$age <- "38"
  alt$extra_field <- "x"
  expect_identical(model_run(model_input = alt)$score, ref)
  g <- jsonlite::fromJSON(do.call(gateway, list(model_input = d)))
  expect_equal(g$score, ref)
  for (s in get_sample_input()) expect_silent(do.call(model_run, s))
})

test_that("bad inputs are rejected", {
  bad <- function(...) do.call(resp_score, utils::modifyList(base, list(...)))
  expect_error(bad(age = 17), "adults")
  expect_error(bad(diagnosis = "other"), "must be one of")
  expect_error(bad(diagnosis = c("asthma", "viral_pneumonia")), "one text value")
  expect_error(bad(mv_hours = -2), "hours")
  expect_error(bad(paco2 = 1000), "mmHg")
  expect_error(bad(cardiac_arrest = "maybe"), "true or false")
  expect_error(bad(pip = "high"), "must be a number")
  expect_error(model_run(model_input = list(age = 40)), "Missing input")
})

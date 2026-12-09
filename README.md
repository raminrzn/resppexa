# resppexa

The **RESP score** (Respiratory ECMO Survival Prediction) for adults receiving ECMO for severe acute respiratory failure, packaged as a ModelsCloud service. It returns an **integer score (−22 to 15)**, the risk class, and the hospital survival **observed in that class** in the derivation cohort. That survival is not an individual probability.

**Source**
- Schmidt M, Bailey M, Sheldrake J, et al. Predicting survival after extracorporeal membrane oxygenation for severe acute respiratory failure: the Respiratory Extracorporeal Membrane Oxygenation Survival Prediction (RESP) score. *Am J Respir Crit Care Med* 2014;189:1374–1382. [doi:10.1164/rccm.201311-2023OC](https://doi.org/10.1164/rccm.201311-2023OC).
- Derivation: 2,355 patients with complete data in the ELSO registry, 2000–2012. External validation: 140 patients from the French PRESERVE cohort (AUROC 0.92).

## Score (Table 3)

| Item | Points |
|---|---|
| Age 18–49 / 50–59 / ≥60 years | 0 / −2 / −3 |
| Immunocompromised | −2 |
| Mechanical ventilation before ECMO <48 h / 48 h–7 d / >7 d | +3 / +1 / 0 |
| Diagnosis (only one): viral pneumonia / bacterial pneumonia / trauma or burn | +3 each |
| Asthma | +11 |
| Aspiration pneumonitis | +5 |
| Other acute respiratory diagnosis | +1 |
| Non-respiratory or chronic respiratory diagnosis | 0 |
| CNS dysfunction | −7 |
| Acute associated non-pulmonary infection | −3 |
| Neuromuscular blockade before ECMO | +1 |
| Nitric oxide before ECMO | −1 |
| Bicarbonate infusion before ECMO | −2 |
| Cardiac arrest before ECMO | −2 |
| PaCO2 ≥75 mmHg | −1 |
| Peak inspiratory pressure ≥42 cmH2O | −1 |

| Score | Class | Observed hospital survival | Patients (derivation) |
|---|---|---|---|
| 6 to 15 | I | 92% | 164 |
| 3 to 5 | II | 76% | 563 |
| −1 to 2 | III | 57% | 1,033 |
| −5 to −2 | IV | 33% | 449 |
| −22 to −6 | V | 18% | 146 |

- **Definitions** (Table 3 footnotes):
  - Immunocompromised: haematological malignancy, solid tumour, solid organ transplantation, HIV or cirrhosis.
  - CNS dysfunction: neurotrauma, stroke, encephalopathy, cerebral embolism, or seizure and epileptic syndromes.
  - Non-pulmonary infection: an acute bacterial, viral, parasitic or fungal infection not involving the lung.
- **Bands:**
  - Ventilation of 48 to 168 hours (7 days) inclusive scores +1.
  - Ages are in completed years.
- **Peak pressure.** The external validation substituted plateau pressure above 30 cmH2O for the peak-pressure item. This service uses peak inspiratory pressure, as the score specifies.
- **All inputs are required.** The paper's sensitivity analysis scored missing items as 0, but that is not part of the score's definition.

## Validation

| Check | Result |
|---|---|
| 1,220 cases computed independently (Python) from Table 3: each band on both sides of its boundary, every diagnosis with all 128 combinations of the binary items, both extremes (−22 and 15), 300 random patients | 1,220 / 1,220 identical score, class and survival |
| Authors' calculator (respscore.com, Wayback Machine copy of February 2024), 3 cases entered by hand on 9 Dec 2026 and covering all 12 items | 3 / 3 identical score (0, 3 and −15) |
| Published worked cases | none from the authors. The CRAN `cliot` documentation gives PaCO2 and PIP −2 each (Table 3: −1), so it was not used |

## Service

`model_run()` takes the following inputs:
- `age`, `immunocompromised`, `mv_hours`
- `diagnosis` (one of `viral_pneumonia`, `bacterial_pneumonia`, `asthma`, `trauma_burn`, `aspiration_pneumonitis`, `other_acute_respiratory`, `nonrespiratory_or_chronic_respiratory`)
- `cns_dysfunction`, `nonpulmonary_infection`
- `neuromuscular_blockade`, `nitric_oxide`, `bicarbonate_infusion`, `cardiac_arrest`
- `paco2` (mmHg), `pip` (cmH2O)

```r
model_run(age = 38, immunocompromised = FALSE, mv_hours = 30, diagnosis = "viral_pneumonia",
          cns_dysfunction = FALSE, nonpulmonary_infection = FALSE, neuromuscular_blockade = TRUE,
          nitric_oxide = FALSE, bicarbonate_infusion = FALSE, cardiac_arrest = FALSE,
          paco2 = 62, pip = 34)
# score 7, class I; observed hospital survival 92%
```

The score is a published fact, reimplemented here with citation; no calculator code was copied. This service is for research and education and is not endorsed by the authors.

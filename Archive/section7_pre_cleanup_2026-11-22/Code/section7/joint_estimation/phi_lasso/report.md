# Which characteristics explain estimated transparency?

**There is one phi per pair-wave.** Both specifications use exactly the same pair-wave outcome. The panel headings describe how the member-level predictors are indexed. The plotted bars are lasso coefficients explaining pair-wave phi.

For example, the higher-CCEI specification includes the higher-CCEI member's math score and her math-score difference from her partner. The sensitivity specification uses the higher-estimated-precision member for those same predictor definitions. This changes the right-hand side of the regression while retaining the same phi on the left-hand side.

**The 46 characteristics show little reliable predictive power for estimated phi in this exercise.** The minimum-error lasso selects a small set, but the full-sample one-standard-error fit selects none of the 46 substantive characteristics, and prediction in held-out classes does not beat a training-mean baseline.

## Main results

| Representation | Penalty | Selected characteristics | Held-out RMSE | R2 versus mean baseline |
| --- | --- | --- | --- | --- |
| Predictors indexed to higher CCEI | Minimum CV error | 10 | 0.455 | -0.0093 |
| Predictors indexed to higher CCEI | One-standard-error rule | 0 | 0.457 | -0.0188 |
| Predictors indexed to higher precision | Minimum CV error | 14 | 0.453 | -0.0004 |
| Predictors indexed to higher precision | One-standard-error rule | 0 | 0.457 | -0.0182 |

The outcome is jointly estimated pair-wave phi. A negative predictive R2 means worse prediction than assigning every held-out pair-wave the mean phi from its training sample. These are nested, class-held-out results, rather than the fit to the same observations used to choose coefficients.

The comparison to a missing-indicator-only baseline is slightly more favorable for the minimum-error fits, but neither fit beats the simpler mean baseline. Full metrics are in [model_summary.csv](outputs/model_summary.csv).

## Higher-CCEI representation: exploratory selections

Own characteristics refer to the higher-CCEI member; differences are her value minus her partner's. A positive coefficient predicts a larger estimated phi. The coefficients below use the minimum-error penalty and express changes in phi per one SD of the characteristic.

| Characteristic | Coefficient per SD | Selected across CV assignments: min | Selected across CV assignments: 1SE |
| --- | --- | --- | --- |
| Male-male pair | 0.0238 | 100% | 0% |
| Endline | 0.0156 | 100% | 0% |
| Classroom exclusion: focal member | 0.0128 | 100% | 0% |
| Teacher encouragement: focal member | -0.0087 | 100% | 0% |
| Female focal member with male partner | -0.0079 | 100% | 0% |
| Selfish classmates: focal minus partner | -0.0051 | 98% | 0% |
| Classroom harassment: focal member | 0.0049 | 100% | 0% |
| Horizontal discussion/PBL: focal minus partner | 0.0030 | 84% | 0% |
| Classroom exclusion: focal minus partner | 0.0029 | 98% | 0% |
| Classroom harassment: focal minus partner | 0.0012 | 84% | 0% |

These are regularized predictive coefficients, not significance tests or causal effects. The frequencies show how often each variable is selected when the CV folds are reassigned 50 times on the same dataset. They do not measure stability to new samples or give an inclusion probability. All 46 coefficients are in [coefficients.csv](outputs/coefficients.csv).

![Minimum-error lasso coefficients](figures/coefficients.png)

## Sensitivity: higher jointly estimated precision

Anchoring the features on the member with higher jointly estimated precision selects 14 characteristics at the minimum-error penalty. The full-sample one-standard-error fit again selects none of the 46 substantive characteristics. Its held-out predictive R2 versus the mean baseline is -0.0004.

| Characteristic | Coefficient per SD | Selected across CV assignments: min | Selected across CV assignments: 1SE |
| --- | --- | --- | --- |
| Male-male pair | 0.0232 | 100% | 50% |
| Selfish classmates: focal member | 0.0195 | 100% | 42% |
| Openness: focal minus partner | 0.0170 | 100% | 50% |
| Endline | 0.0159 | 100% | 24% |
| Classroom sociability: focal minus partner | 0.0149 | 100% | 48% |
| In-class in-degree: focal minus partner | 0.0097 | 100% | 10% |
| Female focal member with male partner | -0.0095 | 100% | 10% |
| Outgoingness: focal minus partner | 0.0092 | 100% | 42% |
| Horizontal discussion/PBL: focal minus partner | 0.0090 | 100% | 0% |
| Classroom belonging: focal minus partner | 0.0068 | 100% | 6% |
| Agreeableness: focal minus partner | -0.0054 | 100% | 0% |
| Fair classmates: focal member | -0.0029 | 98% | 0% |
| Emotional stability: focal minus partner | -0.0002 | 96% | 0% |
| Classroom exclusion: focal member | 0.0001 | 96% | 0% |

The two member rankings disagree in about 30% of usable pair-waves without CCEI ties. This sensitivity representation also uses another parameter from the same joint estimation as phi, so it is not an independent validation of the structural model.

## Sample and mapping of the 46 characteristics

- **1244 pair-waves**, **646 pairs**, and **64 classes** have reported phi.
- Exclude **60** flat cases with missing `phi_hat`; retain the valid estimates at zero and one.
- **928 estimates (74.6%)** are at or near an endpoint.
- In **176 CCEI ties**, average both oriented member rows. Own values become pair averages, signed gaps become zero, and directional gender indicators can equal one half.
- **24 pair-waves** have some missing survey information. Imputation uses training-fold medians. Six deduplicated missing indicators enter as unpenalized technical controls; the substantive selection set remains the 46 characteristics.

The selection set includes wave, math, height, personality, gender composition, friendship/network measures, and classroom/peer perceptions. [Variable definitions](data/variable_dictionary.csv).

## How the penalties and prediction were chosen

Gaussian lasso uses the original phi scale, standardized predictors, and an intercept. Ten-fold CV keeps whole classes together. The minimum-error penalty minimizes validation MSE; the one-standard-error rule chooses the largest penalty whose error is within one SE of that minimum.

Prediction uses ten outer class folds, with five inner class folds choosing the penalty. Imputation medians, standardization, baseline means, and coefficients are estimated using the relevant training observations. No class fixed effects are included: class context is part of the question, and held-out classes have no estimable fixed effect from the training sample.

![Cross-validation error curves](figures/cv_curves.png)

## Interpretation and limits

Phi is the elasticity of the collective weight ratio with respect to the precision ratio. A larger phi means stronger responsiveness to relative rationality; the realized weight advantage also depends on the members' precision gap.

This exercise predicts **estimated phi**, using point estimates from a five-parameter joint fit. It does not propagate first-stage estimation uncertainty. The large endpoint mass and the excluded flat cases limit what can be inferred about latent deliberative transparency. The stored fixed-nuisance slice is not a genuine profile likelihood and is not used as a precision weight.

The selected minimum-error variables provide exploratory leads. With no held-out gain over the mean baseline and no substantive variables in the one-standard-error fits, these results do not establish that the selected survey characteristics reliably explain transparency or mediate rationality's effect.

## Files

- [Reproduce the analysis and read the design](README.md)
- [All coefficients and selection frequencies](outputs/coefficients.csv)
- [Nested prediction metrics](outputs/model_summary.csv)
- [Held-out predictions](outputs/nested_predictions.csv)
- [CV fold audits](outputs/fold_audit.csv)
- [Run settings and provenance](outputs/run_metadata.json)
- [Validation results](outputs/validation.json)


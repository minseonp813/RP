# Independent Study C validation

Current launcher: [`10_Section7.py`](../10_Section7.py) in `Code`. Historical command paths below are retained as recorded.

Validated `Replication_Package/section7/study_C_data_based.py` and `analyze_C.py` without editing either source. All generated test files are under `/private/tmp/rp_section7_review/study_c_smoke/`. The supplied archived MLE estimates were copied to `estimation/member_estimates.csv` and explicitly labeled by `member_estimates.snapshot.json`; these tests do not claim fresh parameter estimation or reproduction of the absent original MM implementation. Original MM scripts/estimates were not recovered in the bounded local search.

## Result

**Corrected implementation passes the tested numerical and execution checks.** The integration corrected one substantive bug found during this review before starting the full Study C run: raw observed choices need expenditure-normalized prices when passed to the unit-expenditure Python RP core.

| Check | Result |
|---|---|
| Tiny MLE simulation: phi=0,.25,1; one random re-matching; max3 pairs/wave/rep; actual pairs retained | Exits0; 36 pair rows (6 actual +6 random per phi) |
| One-worker vs spawned two-worker execution | CSV byte-identical, before and after normalization correction |
| Phi-independent matching/donor schedule | Pass; function has no phi input; repeated schedules identical; capped schedule retains exactly the same seeds/donors as corresponding rows from the uncapped schedule |
| Common random draws across phi | Same budget arrays and same post-function RNG state for phi0,.25,1 |
| Alpha and baseline collective precision | Matches r_i^phi/(r_i^phi+r_j^phi) and (r_i^phi+r_j^phi)^2/(r_i^(2phi)/r_i+r_j^(2phi)/r_j) |
| Boundary phi=0 | Alpha exactly .5 |
| Boundary phi=1 | Collective precision equals r_i+r_j |
| fullrg counterfactual | Same weights/budgets; collective precision r_i+r_j for every phi; base/fullrg outputs coincide at phi1 (allowing floating-point r_g representation) |
| RP adding-up | Max abs(I_i+I_j−1)=0 and max abs(M_i+M_j−1)=0, base and fullrg |
| Fresh metadata | Consistent arguments, 2,608 member-waves, 36 pair rows, common schedule hashes and correct archived-estimate SHA256 |
| analyze_C CLI | Corrected `--estimator mle --smoke` exits0, produces summary/identification CSVs, two LaTeX tables and three PDFs |
| Metadata safeguards | Wrong estimator, wrong mode or omitted --smoke with limited data each exits2 |
| Interpolation | No extrapolation; test of nonmonotone input returns first observed crossing as documented |

Tiny runs use chunksize20 with only six jobs per wave/phi, so the two-worker branch verifies spawning and serialization but does not distribute a single batch over both workers. It nevertheless yields exactly the same output as direct one-worker execution.

## Price-normalization finding and fix verification

Raw observed payoff coordinates do not exhaust the nominal budget exactly because of source rounding: maximum |P·X−1| over observed rounds=.0017905926372396852. Main R `programs/ex_cross.R` explicitly compares e(P_i·X_i) to P_i·X_j; Python `rpd_core.py` works on unit own expenditure. After the raw-choice change, passing unnormalized P=1/A altered individual CCEIs. In 24 smoke members the largest discrepancy was .001119194037093818; for student1510217 at baseline, canonical CCEI=.8436665779920087, unnormalized core=.8447857720291025.

The narrow fix preserves X and divides each price row by P·X. Verification across all 2,608 member-waves now gives maximum absolute CCEI discrepancy from canonical data 4.440892098500626e−16 (none over1e−12); normalized own-expenditure residual 2.220446049250313e−16. For six actual pair-waves, using the raw observed individual and group choices with normalized prices reproduces canonical Ihat_ig within4.996003610813204e−16. Metadata records raw budget residual separately and explains observed-price normalization.

Evidence files:
- `canonical_CCEI_validation.json`: all2,608 member CCEI comparisons and corrected source hash.
- `raw_normalization_evidence.json`: six actual pair-wave distance comparisons.
- `postfix_validation.json`: corrected worker, fullrg, metadata and CLI checks.
- `formula_schedule_checks.json`: formula/schedule checks (written before the normalization correction; its source hashes identify that earlier source).
- `pre_normalization/`: isolated old smoke outputs retained as failure evidence; superseded by corrected smoke results at the normal test paths.

Corrected Study C SHA256: `58bbbd2998b74886ef07f95944e0c788ba1eae2258f92ff1de54a176a59ea7dd`. Analyze C SHA256: `b4c5f91de5d4ed8e19ca88cacae598c3486250b63201c4ebdb72eceab7a117e7`.

## Interpretation and provenance limits

These tests establish execution, RP convention consistency, formulas, common random draws and reproducibility. They do not establish that the reconstructed MM estimator recovers the missing original MM estimates or that full-study moments match the paper. Tiny-sample matched phi/weights are meaningless scientific results and remain in `_smoke` outputs. Full-run comparison must retain discrepancies.

The analysis fits I on a relative-rationality measure and M with pair-clustered covariance over simulated pair rows. These standard errors describe conditional simulation regressions; they omit first-stage parameter uncertainty and dependence induced by reusing the same experimental members across random re-matchings. The interpolation is moment calibration, not a likelihood estimate or a confidence interval for phi. Nonmonotone simulation moments can have multiple crossings; the implementation reports the first crossing and records this policy.

## Validator and driver review

`7_Section7.py` forwards stage arguments through subprocesses with a consistent output-root environment and identifies archival MLE/reference figure checks separately. `validate_results.py` retains mismatches, labels reconstruction provenance and explicitly sets exact historical reproduction=false. No blocking logic issue found in their inspected versions.

The analyzer's Figure 4 target label matches the supplied current PDF. The embedded annotation in the historical Figure 8 asset still says Figure 3; the integrated plot corrects it. The validator's Figure 8(b) comparison uses nine-decimal frozen-summary precision and labels the field `matches_target_rounding`; its evidence field distinguishes this reference comparison from the paper's two-decimal display.

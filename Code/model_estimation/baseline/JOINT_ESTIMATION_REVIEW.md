# Joint estimation: model, computation, and evidence for review

> Historical 2% baseline. The manuscript now adopts the Gaussian-choice estimates
> without the uniform-choice mixture in
> [the current model workflow](../README.md). Use
> `python3.13 10_model_estimation.py outputs` and `python3.13 10_model_estimation.py validate`
> from `Code` for the adopted results. The details below document the preserved
> baseline; its fingerprinted sources and saved estimates remain unchanged.

This note documents the current five-parameter estimator and the descriptive exercises built from it. The estimation unit is one pair in one wave. Each problem uses 18 individual choices from each member and 18 distinct collective choices, for 54 choices. The current sample contains 652 pairs observed twice: 1,304 estimation problems and 2,608 member-wave estimates. All five parameters may change between waves.

The current results are numerically checked point estimates under a maintained structural model. They do not yet include joint confidence sets, a full quadrature-sensitivity refit, or out-of-sample validation. A relation between jointly fitted precision and observed group alignment is an in-sample compatibility check because collective choices help estimate precision.

## 1. Source and output map

Paths below are relative to `Code/section7` unless otherwise stated.

| Item | Current source or output | Role |
|---|---|---|
| Joint estimator | [joint_estimation/estimate_joint.py](joint_estimation/estimate_joint.py) | Five-parameter likelihood, score, starts, refinement, checkpoints |
| Shared empirical utility and probability code | [estimate_model.py](estimate_model.py) | Shifted CRRA, normalization, choice grid, Gaussian likelihood, raw-data mapping |
| Conditional scalar optimizer | [estimate_pair_phi.py](estimate_pair_phi.py) | Earlier conditional estimates used as starts; fixed-nuisance checks within joint fitting |
| Current fitted points | [pair estimates](joint_estimation/results/pair_estimates.csv), [member estimates](joint_estimation/results/member_estimates.csv) | One row per pair-wave or member-wave |
| Optimization provenance | [starts](joint_estimation/results/optimizer_starts.csv), [metadata](joint_estimation/results/fit_metadata.json), [configuration](joint_estimation/results/run_configuration.json) | Initial/final candidates, selected points, numerical settings, hashes |
| Parameter appendix | [summary table](joint_estimation/table4/appendix/parameter_summary.tex), [parameter reader](joint_estimation/plot_diagnostics.py) | Parameter distributions, moments, and boundary counts |
| Precision-distance regressions | [table_precision_distance.py](table_precision_distance.py), [Table 4 README](joint_estimation/table4/README.md) | Repeats the Table 3 specifications with joint precision |
| Weight-alignment conversion | [plot_alpha_alignment.py](joint_estimation/plot_alpha_alignment.py), [alignment README](joint_estimation/alpha_alignment/README.md) | Descriptive relation between fitted weights and observed alignment |
| Numerical audit | [final_numerical_audit.json](../../Logs/joint_estimation_2026-11-22/final_numerical_audit.json), [selected_numerical_checks.json](../../Logs/joint_estimation_2026-11-22/selected_numerical_checks.json) | Reconstruction, score, local optimization, and selected quadrature checks |
| Current output verification | [joint_estimation/validate.py](joint_estimation/validate.py) | Verifies the current fitted outputs and downstream summaries |

The metadata fingerprints the three input datasets, the starting estimates, the relevant estimation sources, and the exported estimates. Archived earlier configurations and checks remain in `Logs/joint_estimation_2026-11-22/`. An interrupted provisional run is development history, not an alternative final sample.

## 2. Preferences, grid, and individual choice probabilities

### Utility and its scale

Let \(x=(x_1,x_2)\) be the two state-contingent payoffs, measured in **thousand KRW**. States have equal probability. The empirical estimator uses shifted CRRA:

\[
\widetilde u(x;\rho)=
\begin{cases}
\displaystyle\frac{(x_1+W)^{1-\rho}+(x_2+W)^{1-\rho}}{2(1-\rho)},&\rho\ne1,\\[4pt]
\displaystyle\tfrac12\{\log(x_1+W)+\log(x_2+W)\},&\rho=1,
\end{cases}
\qquad W=0.03.
\]

The 30-KRW shift keeps corner utility finite. The code uses the log branch when \(|\rho-1|<10^{-10}\). It then fixes two utility anchors:

\[
u(x;\rho)=
\frac{\widetilde u(x;\rho)-\widetilde u((0.3,0.3);\rho)}
{\widetilde u((3,3);\rho)-\widetilde u((0.3,0.3);\rho)}.
\]

Thus \(u((0.3,0.3);\rho)=0\) and \(u((3,3);\rho)=1\) for every member. This normalization fixes the utility units in which noise precision is measured and preferences are pooled. A change in normalization, payoff shift, or payoff units need not leave numerical precision estimates or the pooling weights unchanged.

The empirical estimation uses observed budgets and the shifted utility above. Historical simulations are archived and do not enter this likelihood or the current Table 4 and alignment outputs.

### Mapping observed choices to the grid

For observed intercepts \(A_t=(A_{1t},A_{2t})\), the alternatives are

\[
s_k=k/100,\quad k=0,\ldots,100,\qquad
x_{tk}=(A_{1t}s_k,A_{2t}(1-s_k)).
\]

The raw intercepts and coordinates are divided by 1,000. The observed expenditure share is calculated from the first coordinate,

\[
s_t^{obs}=\operatorname{clip}\!\left(\frac{\texttt{coord\_x}_t}{\texttt{intercept\_x}_t},0,1\right),
\qquad k_t=\operatorname{rint}(100s_t^{obs}).
\]

`numpy.rint` rounds to the nearest integer, with ties to an even integer. This is nearest-grid mapping in share space; the likelihood is for the snapped grid alternative, not a density for the original continuous coordinate or an interval probability. Both individual and collective choices follow this convention.

### Gaussian random utility with a fixed tremble

For member \(m\), an alternative on an individual budget has evaluation

\[
v_{mtk}=u(x_{tk};\rho_m)+r_m^{-1/2}\varepsilon_{mtk},
\qquad \varepsilon_{mtk}\overset{iid}{\sim}N(0,1).
\]

The member selects the largest evaluation. Conditional on the selected alternative's shock \(e\), independence gives the exact one-dimensional Gaussian integral

\[
P_{RU}(k\mid U_t,r)
=\int_{-\infty}^{\infty}\varphi(e)
\prod_{\ell\ne k}\Phi\!\left(e+\sqrt r(U_{tk}-U_{t\ell})\right)\,de.
\]

Here \(\varphi\) and \(\Phi\) are the standard normal density and CDF. This is a multinomial normal random-utility probability, not a logit approximation. The code **numerically approximates this integral** with 48-node Gauss-Hermite quadrature. If \((h_q,w_q)\) are the Hermite nodes and weights, the normal nodes are \(e_q=\sqrt2h_q\) and weights are \(w_q/\sqrt\pi\).

A fixed probability \(\tau=0.02\) of uniform choice on the 101 alternatives is added:

\[
P(k\mid U_t,r)=(1-\tau)P_{RU}(k\mid U_t,r)+\tau/101.
\]

The tremble rate is not estimated. It bounds each chosen-alternative probability away from zero and changes which observations drive the fit. The code evaluates CDFs and quadrature sums in log space, using `log_ndtr`, `logsumexp`, and `logaddexp`.

## 3. Collective choice and the five fitted parameters

For a collective budget, members draw fresh, independent evaluation errors. Their assessed reliability weights are \(w_m=r_m^\phi\), where \(0\le\phi\le1\). The pair maximizes

\[
w_i\{u_i(x)+r_i^{-1/2}\varepsilon_i(x)\}
+w_j\{u_j(x)+r_j^{-1/2}\varepsilon_j(x)\}.
\]

Dividing by \(w_i+w_j\) leaves the same choice and yields

\[
u_g(x)=\alpha_i u_i(x)+(1-\alpha_i)u_j(x),
\qquad
\alpha_i=\frac{r_i^\phi}{r_i^\phi+r_j^\phi}.
\]

The variance of the pooled normal error is

\[
\sigma_g^2=\frac{\alpha_i^2}{r_i}+\frac{(1-\alpha_i)^2}{r_j},
\qquad
r_g=\frac1{\sigma_g^2}
=\frac{(r_i^\phi+r_j^\phi)^2}{r_i^{2\phi-1}+r_j^{2\phi-1}}.
\]

The collective probability is the same Gaussian integral and tremble mixture evaluated at \((u_g,r_g)\). There is **no free group-noise parameter**. The derived \(r_g\) is not clipped at the individual precision cap.

| Parameter | Role | Fitted range |
|---|---|---:|
| \(\rho_i\), \(\rho_j\) | Curvature of each member's normalized shifted-CRRA utility | Each \([0.005,10]\) |
| \(r_i\), \(r_j\) | Inverse variance of each member's evaluation error in the fixed utility scale | Each \([0.001,10000]\) |
| \(\phi\) | Responsiveness of assessed reliability to true fitted precision; changes both collective weights and collective precision | \([0,1]\) |

Useful restrictions and limiting cases are

\[
\log\frac{\alpha_i}{1-\alpha_i}=\phi\log\frac{r_i}{r_j},
\]

\[
\phi=0:\quad \alpha_i=\tfrac12,\quad r_g=\frac{4r_ir_j}{r_i+r_j};
\qquad
\phi=1:\quad \alpha_i=\frac{r_i}{r_i+r_j},\quad r_g=r_i+r_j.
\]

At positive \(\phi\), the higher-precision member necessarily receives the larger weight. Negative precision-weighting and weights more unequal than precision-proportional weighting are excluded by the maintained range for \(\phi\). With \(r_i=r_j=r\), \(\alpha_i=1/2\) and \(r_g=2r\) for every \(\phi\).

The structural interpretation of \(\phi\) as transparency relies on the maintained deliberation mechanism. It is not a directly observed communication measure. Estimated precision measures fit to the specified CRRA, stability, and Gaussian-noise model; it can also absorb unmodeled preference variation or misspecification. The estimator does not separately identify these sources of apparent inconsistency.

## 4. Likelihood and data accounting

For one pair-wave, let \(\theta=(\rho_i,r_i,\rho_j,r_j,\phi)\). The objective is

\[
\ell(\theta)
=\sum_{t=1}^{18}\log P(k_{it}\mid u_i,r_i)
+\sum_{t=1}^{18}\log P(k_{jt}\mid u_j,r_j)
+\sum_{t=1}^{18}\log P(k_{gt}\mid u_g,r_g).
\]

The same \((\rho_m,r_m)\) enters member \(m\)'s individual term and the collective term. Joint precision therefore uses collective choices as well as the member's 18 individual choices. This is one joint estimator, not a first-stage individual estimator followed by a conditional estimate of \(\phi\).

The canonical sample is taken from `Code/data/panel_individual.dta`; `base_raw.dta` and `end_raw.dta` supply choices. Pair roles are sorted by member identifier, with reciprocal partners checked. Each raw collective choice appears on two members' records. The code checks that there are exactly two identical copies of its coordinates, intercepts, and mapped index, and then uses that collective choice once. The audit also verifies 18 distinct individual rounds per member and 18 collective rounds per pair-wave. Across the sample, there are 46,944 individual and 23,472 collective choices: **70,416 unique choices**.

The likelihood treats evaluation shocks as independent across alternatives, rounds, and members, with fresh shocks for collective choices. It does not model serial dependence, communication-induced correlation between members' evaluation errors, or an extra collective implementation error. There are no restrictions linking a pair's two waves in the estimator.

## 5. Optimization and derivatives

### Coordinates, starts, and candidate retention

The optimizer uses

\[
\eta=(\log\rho_i,\log r_i,\log\rho_j,\log r_j,\phi)
\]

with explicit box bounds. Keeping \(\phi\) in its original coordinate allows exact endpoint solutions. Each problem starts from the earlier individual-only refined MLE and NLLS/MM estimates. For each family, it tries \(\phi=0,0.5,1\), plus that family's earlier conditional estimate when finite; duplicate start vectors are removed. These are two starting families for the **same joint likelihood**, not two joint estimation methods.

Each unique start is optimized by bounded L-BFGS-B, with at most 500 iterations, `ftol=1e-13`, `gtol=1e-7`, and at most 40 line-search steps. Its feasible initial point remains eligible if optimization fails to improve its log likelihood within the code's \(10^{-9}\) retention tolerance. Among candidates within \(10^{-8}\) of the best retained log likelihood, the code first prefers a converged candidate and then the larger likelihood. Thus the selected candidate may differ from the literal highest retained likelihood by at most that equivalence tolerance.

### Probability score and chain rule

Let \(V=\sqrt r\,U\), so the probability integral depends on gaps \(V_k-V_\ell\). At quadrature node \(q\), define

\[
z_{q\ell}=e_q+V_k-V_\ell,\qquad
a_q=\frac{(w_q/\sqrt\pi)\prod_{\ell\ne k}\Phi(z_{q\ell})}
{\widehat P_{RU}(k)}.
\]

The derivative of \(\log\widehat P_{RU}(k)\) with respect to \(V_\ell\), \(\ell\ne k\), is

\[
-\sum_q a_q\frac{\varphi(z_{q\ell})}{\Phi(z_{q\ell})}.
\]

The selected alternative's derivative is minus the sum of the others. The mixture score multiplies all these derivatives by the posterior random-utility responsibility

\[
\frac{(1-\tau)\widehat P_{RU}(k)}{(1-\tau)\widehat P_{RU}(k)+\tau/101}.
\]

The inverse Mills ratio is evaluated with `erfcx` for negative arguments to avoid unstable tail division. The chain rule propagates this score through \(\sqrt r\), \(\alpha\), and \(r_g\). For coordinates \((\log r_i,\log r_j,\phi)\),

\[
d\alpha=\alpha(1-\alpha)\{\phi,-\phi,\log(r_i/r_j)\},
\]

\[
d\sigma_g^2
=2\left(\frac\alpha{r_i}-\frac{1-\alpha}{r_j}\right)d\alpha
-\left\{\frac{\alpha^2}{r_i},\frac{(1-\alpha)^2}{r_j},0\right\},
\qquad d\log r_g=-d\sigma_g^2/\sigma_g^2.
\]

Only the normalized-utility derivative with respect to \(\log\rho\) is numerical: a centered difference with step \(10^{-5}\). The score is therefore analytic for the quadrature probability and pooling transformations, with this finite-difference utility derivative. It is not an entirely symbolic gradient of the continuous integral.

### Refinement and continuation

After selecting a candidate, the code holds the four member parameters fixed and evaluates a 101-point \(\phi\) grid. It retains endpoints and refines each scalar grid local maximum. A feasible gain above \(10^{-6}\) restarts **all five parameters** from the improved point. If this check does not call for a restart but the largest projected negative-log-likelihood gradient exceeds \(10^{-3}\), feasible gradient-direction probes and nearby boundary points supply another joint restart. There are at most six combined refinement rounds.

For a minimization score, a positive gradient at a lower bound or negative gradient at an upper bound points outside the feasible box and is set to zero in the projected-gradient diagnostic. A small projected gradient is a local stationarity check; it is not a precision-of-estimation measure.

The current output continues a completed earlier multistart run. All 8,524 inherited candidate records are preserved, and 1,304 new joint refinements were added. The earlier run used `ftol=1e-10` and `gtol=1e-5`; the current refinements use the tighter tolerances above. Continuation verifies objective settings, input hashes, relevant likelihood source hashes, archived output hashes, and pair-wave coverage. It reevaluates inherited retained points and keeps them eligible. `--resume` requires an exactly matching configuration fingerprint. Metadata records the continuation archive and distinguishes inherited from new starts.

These safeguards reduce avoidable local-fitting and bookkeeping errors. They do not establish a global maximum of the five-dimensional likelihood.

## 6. Identification, reporting, and uncertainty

A **fixed-nuisance slice** is

\[
\ell_{slice}(\phi)=\ell(\widehat\rho_i,\widehat r_i,
\widehat\rho_j,\widehat r_j,\phi).
\]

The stored flatness flag means the range of its 101 grid values is at most \(10^{-8}\). A **profile likelihood** would instead compute

\[
\ell_{profile}(\phi)=\max_{\rho_i,r_i,\rho_j,r_j}\ell(\rho_i,r_i,\rho_j,r_j,\phi).
\]

The latter has not been computed for the joint estimator. Earlier conditional estimation files contain conditional LR support sets, but those are not joint profile confidence sets and should not be transferred to these joint estimates.

When the fixed-nuisance slice is flat, `phi_hat` is missing; `phi_optimizer` preserves the representative optimizer coordinate. If fitted precisions are equal, \(\alpha=1/2\) and \(r_g=2r\) remain reported because they do not depend on \(\phi\). In a flat unequal-precision case, reported \(\alpha\) and \(r_g\) would also be missing; their explicitly named optimizer fields would remain. In the **current output**, all 60 flat cases have exactly equal fitted precisions: 55 have both at the upper precision cap and five have both at the lower cap.

Near-equal precisions weaken the weight channel because \(\partial\log[\alpha/(1-\alpha)]/\partial\phi=\log(r_i/r_j)\). Equal member tastes can weaken the collective utility-weight channel, although with unequal precisions \(\phi\) can still affect group noise. Curvature and precision can trade off in fitting only 18 individual choices per member; group choices add restrictions but do not guarantee that all five parameters are well determined.

Boundary flags use a 0.1% relative tolerance for \(\rho,r\) and an absolute \(10^{-6}\) tolerance for \(\phi\). Current descriptive results are:

| Parameter | Reported / all | Mean | Median | At/near lower bound | At/near upper bound |
|---|---:|---:|---:|---:|---:|
| \(\rho\) | 2,608 / 2,608 | 1.0182 | 0.3063 | 971 (37.2%) | 23 (0.9%) |
| \(r\) | 2,608 / 2,608 | 2,541.82 | 84.97 | 193 (7.4%) | 583 (22.4%) |
| \(\phi\) | 1,244 / 1,304 | 0.5665 | 0.8173 | 345 (26.5% of all) | 583 (44.7% of all) |

There are 316 interior reported \(\phi\) estimates. Of the 1,244 reported estimates, 928 (74.6%) are at/near an endpoint. The 60 missing values account for 4.6% of pair-waves. These distributions describe fitted points, not an estimated latent population distribution. Numerical caps, sampling noise, restrictions, and weak identification may all contribute to boundary mass. The heterogeneous joint mean \(\phi\) is also a different estimand from a common-\(\phi\) simulation calibration.

No joint standard errors, confidence intervals, or bootstrap intervals are supplied. Subsequent regressions treat the estimated precisions as fixed; conversion fits and marker coordinates also lack propagated estimation uncertainty. Numerical convergence and a nonflat slice do not establish statistical precision.

## 7. What Table 4 and the alignment conversion establish

### Table 4: repeat the observed distance specification with fitted precision

Table 4 replaces the CCEI predictor in the Table 3 specifications with either \(1\{\widehat r_i\ge\widehat r_j\}\) or the standardized \(\log(\widehat r_i/\widehat r_j)\). Precision ties count both members as higher. The log-ratio is divided by its sample SD **over all 2,608 member-waves before excluding undefined distance**: 6.8060918749. It is not standardized within the regression sample or within wave.

All six columns use 2,560 member-waves with defined `I_ccei` and `M_ccei`, 64 classroom clusters, and `M_ccei` as a control. Columns 1–2 and 4–5 absorb classroom fixed effects; columns 3 and 6 absorb individual fixed effects. Columns 2–3 and 5–6 add the established member/difference, friendship, missingness, and corner/midpoint share controls; the individual-FE specifications omit the two gender-composition indicators. Control missing values are filled with zero as in the current generator. The fixed effects are absorbed by demeaning. The displayed \(R^2\) is the overall centered coefficient of determination, including fixed effects.

| Column | Precision predictor | Coefficient | Classroom-clustered SE |
|---:|---|---:|---:|
| 1 | Higher fitted precision | -0.117663 | 0.015662 |
| 2 | Higher fitted precision | -0.094968 | 0.016420 |
| 3 | Higher fitted precision | -0.071801 | 0.025733 |
| 4 | Standardized log precision ratio | -0.053378 | 0.007152 |
| 5 | Standardized log precision ratio | -0.040785 | 0.006723 |
| 6 | Standardized log precision ratio | -0.032975 | 0.010628 |

The covariance correction is \(G/(G-1)\,(N-1)/(N-K)\), with \(K\) the retained nonconstant-within columns. Absorbed fixed effects nested within classroom clusters are not added to \(K\). The table preserves the existing normal-reference significance convention; all six reported precision coefficients satisfy its 1% threshold. [The independent R check](joint_estimation/table4/verify_joint_table4.R) reproduces these coefficients and this covariance convention. None of these regression standard errors incorporates uncertainty in fitted \(r\).

The negative coefficients recover the qualitative Section 5 alignment pattern using a model-based precision measure. They show compatibility between the fitted model and the observed distance pattern. The exact coefficients are not algebraic consequences of the likelihood because RP distance is a separate nonlinear statistic. Nevertheless, the joint fit uses group choices, and precision-based weighting is built into the model. This is not an independent test of that weighting mechanism. Replacing CCEI also does not establish incremental explanatory power **conditional on CCEI**; that requires a specification with both measures and an appropriate interpretation of generated predictors.

### Alignment conversion: a descriptive scale comparison

The current Figure 8 contains one panel without an embedded title or subtitle.
Its horizontal variable is the fitted member weight \(\widehat\alpha_m\),
complementary within each pair-wave. Its vertical variable uses actual choices:

\[
A_m=\tfrac12-I^*_{mg}=\tfrac12-(I_{mg}-M_{mg}).
\]

No choices are simulated for this figure. The CSV retains all 2,608 member-waves
(and the raw-alignment column for verification). Alignment is undefined for 48.
All 2,560 defined observations enter scatter bins and OLS, including the 774
with exactly \(\alpha=1/2\). This is the Table 3 analysis sample:
**2,560 member-waves / 1,280 pair-waves**, with 1,288 baseline and 1,272 endline
member-waves.

Twenty target quantiles produce 14 pooled bins because tied weights remain
together and duplicate cutpoints are removed. The black dashed line is
unweighted OLS on all 2,560 underlying observations, not on the 14 bin means. Gray dotted lines mark one-half on both axes. All
defined adjusted alignments, including values outside \([0,1]\), enter means
and OLS even though the displayed vertical range is \([0,1]\).

| Pooled measure | OLS intercept | OLS slope | Correlation |
|---|---:|---:|---:|
| Revealed-preference alignment | 0.371964 | 0.256071 | 0.323873 |

The positive slope shows that fitted weight and observed alignment covary.
A slope below one describes this fitted relationship; it does not prove that
RP distance universally compresses structural weights. The same collective
choices enter fitted weights and observed distance.

The diamonds reproduce **Figure 4(a)'s simple category means**, using
all 2,560 defined-distance observations, including half weights. Their source
is `Code/results/figures/ccei_IminusM_by_higher_ccei_stats.csv`, generated by
`07_Figures_Main.R` and `programs/category_mean_summary.R`. The means average
observed \(I^*\) within each CCEI category without classroom adjustment.
The current verifier independently reconstructs those averages from the
canonical panel and checks the saved statistics.

Higher CCEI means \(CCEI_i\ge CCEI_j\), with both members higher in ties;
the group sizes are 1,459 and 1,101. If Figure 4(a)'s mean
distance is \(\overline d_h\), the diamond uses

\[
y_h=\tfrac12-\overline d_h,\qquad
x_h=(y_h-\widehat a)/\widehat b.
\]

| CCEI group | Figure 4(a) mean distance | Diamond alignment | Alignment-matched weight |
|---|---:|---:|---:|
| Higher, hollow red diamond | -0.033722423 | 0.533722423 | 0.631691468 |
| Lower, filled red diamond | 0.044687571 | 0.455312429 | 0.325487873 |

The diamond coordinates are **alignment-matched weights**, not actual group
mean estimated weights. The current version uses the exact Figure 4(a)
means, giving matched weights of 0.632 and 0.325 when rounded to three
decimals. The fitted line is unchanged by retaining half weights; bin means and the correlation change. Actual mean fitted
weights among the full defined-distance CCEI groups are 0.584652 and
0.387823. The CCEI tie convention and unequal group sizes mean these are
not two complementary members of a representative pair.

[Mapping summaries](joint_estimation/alpha_alignment/mapping_summary.csv),
[marker coordinates](joint_estimation/alpha_alignment/alignment_markers.csv),
and [verification code](joint_estimation/validate.py) record the definitions
and checks.

## 8. Completed numerical checks and their scope

The [final audit](../../Logs/joint_estimation_2026-11-22/final_numerical_audit.json) records 69 passed checks and no remaining flagged material issue under those checks. It independently reconstructs all 1,304 final likelihoods and all new refinement likelihoods; it reuses the archived independent likelihood audit for the 8,524 inherited starts. The reconstruction shares the documented utility function and raw-to-grid convention, while rebuilding probability integrals, pooled weights/variance, role orientation, and candidate bookkeeping.

| Check | Recorded result | Scope |
|---|---|---|
| Final data coverage and deduplication | Canonical 1,304 pair-waves / 2,608 member-waves; 54 unique choices each | Full current sample |
| Source/input/output provenance | Recorded hashes agree | Files checked at the audit date |
| Reconstructed final likelihood | Maximum component/total error \(6.82\times10^{-13}\) | All current fits; same 48-node objective |
| Derived weight/precision | Maximum weight error \(2.22\times10^{-16}\); relative precision error \(1.68\times10^{-13}\) | All current fits |
| Selected numerical convergence | 1,304 / 1,304 | Optimizer status, not global optimality |
| Final projected gradient | Maximum 0.000296348; no exhausted stationarity refinement | All selected current fits |
| Fixed-nuisance \(\phi\) check | Maximum remaining reported gain \(6.56\times10^{-9}\); no exhausted refinement | Stored grid/local scalar check; audit reevaluates its maximum and an 11-point subset |
| Final feasible-direction probes | No positive improvement in the recorded probes | 15 selected cases, not an exhaustive neighborhood search |
| Score against finite differences | Maximum scaled interior error \(8.48\times10^{-7}\) | Eight selected earlier fits; same score/objective definitions |
| Member-label swap | Maximum component error \(1.42\times10^{-14}\) | Eight selected earlier fits |
| Bounded Nelder-Mead cross-check | Maximum gain \(3.38\times10^{-8}\) | Six selected earlier fits; another local method |
| 48 versus 192 quadrature nodes | Maximum absolute total-log-likelihood change 0.0186846 | Eight selected fixed fitted points; no high-node refitting |
| Checkpoint resume | All 1,304 reused; three estimate/start exports byte-identical | Recorded resume validation |
| Table 4 and mapping | Independent regression and mapping checks passed | Conditional on saved fitted estimates and current canonical panel |

The selected checks precede the final continuation. The final audit verifies that their likelihood, score, and assembly definitions were unchanged; this is not a claim that every selected check was rerun at every final point. The tighter continuation increased total log likelihood by 5.40556, with a largest individual improvement of 3.81496, while preserving previous candidates. That improvement illustrates why an optimizer success flag alone was insufficient.

## 9. Concrete points for the final reviewer

1. **Confirm the estimand and restrictions.** Decide whether pair-wave \(\phi\), positive CRRA curvature, \(\phi\in[0,1]\), and the deterministic link between weights and group noise are the intended maintained model. A fitted endpoint is a constrained estimate, not direct evidence of literally absent or complete transparency.
2. **Assess the maintained noise and preference assumptions.** The current model fixes the payoff shift, utility anchors, tremble rate, normal alternative-specific errors, independence, and within-wave preference stability. Sensitivity to these choices would help distinguish the substantive pooling pattern from specification-specific fit.
3. **Check numerical integration sensitivity where it can matter.** Eight selected fixed-point checks show small but nonzero 48-versus-192-node likelihood differences, up to 0.0187. They do not establish stability of estimates or candidate ranking. A broader high-node audit and selected refits would address that question.
4. **Assess bounds and practical identification.** Precision is at/near its upper cap for 22.4% of members, and curvature at/near its lower cap for 37.2%. Consider targeted wider-bound fits, genuine nuisance-profile likelihoods, and sensitivity of downstream results. A flat fixed-nuisance slice is a reporting diagnostic, not a complete identification analysis.
5. **Add statistical uncertainty before treating latent estimates as precise measurements.** A joint profile or suitable bootstrap should allow all five parameters to change. Downstream intervals should reflect parameter estimation and the pair/class dependence relevant to the reported exercise. Current clustered Table 4 errors address regression residual dependence only.
6. **Separate model compatibility from validation.** Table 4 and the alignment conversion reuse collective choices. Independent individual-only estimates, held-out collective choices, or a suitable predictive comparison would bear more directly on external validation. The current results do not establish incremental precision effects conditional on CCEI or a causal communication mechanism.
7. **Keep sample and scale descriptions explicit.** Table 4, scatter/OLS, and CCEI markers all use the 2,560 Table 3 observations. The inverse-regression diamond at 0.6317 is an alignment-matched weight, not the higher-CCEI group's actual mean fitted influence.

## 10. Reproduction

From the repository's `Code` directory, use a Python environment with the four dependencies in [requirements.txt](requirements.txt): NumPy, pandas, SciPy, and Matplotlib. For example:

```sh
python3 -m pip install -r section7/requirements.txt
python3 10_Section7.py outputs
python3 10_Section7.py validate
```

`outputs` regenerates Table 4, the alignment conversion, and the parameter appendix from the saved joint estimates. The separate stages are `table4`, `alignment`, and `parameters`; `check` is also a verification entry point. These stages do not refit the model. The code retains the existing output paths so the working Section 7 TeX file can include the regenerated assets.

### Frozen numerical helpers and starting inputs

The cleanup retains `estimate_model.py`, `estimate_pair_phi.py`, and `joint_estimation/estimate_joint.py` byte-unchanged. Besides supplying data and probability helpers, their recorded fingerprints protect continuation and resume. The joint run needs four **frozen starting-result inputs outside `Code/section7`**, with their existing metadata:

| Starting input, relative to `Code` | Purpose |
|---|---|
| `results/section7/estimation/member_estimates_mm.csv` | NLLS/MM member starting parameters |
| `results/section7/mle_individual/estimation/member_estimates.csv` | Refined individual-only MLE starting parameters |
| `results/section7/pair_phi/mm/pair_phi_estimates.csv` | Conditional MM-family starting \(\phi\) |
| `results/section7/pair_phi/mle/pair_phi_estimates.csv` | Conditional MLE-family starting \(\phi\) |

Those estimates are inputs to the current replication, not extra joint estimators to run before every output rebuild. Their hashes are listed in [fit_metadata.json](joint_estimation/results/fit_metadata.json). The raw inputs are `data/base_raw.dta`, `data/end_raw.dta`, and `data/panel_individual.dta`, also relative to `Code`.

### Estimation, continuation, and resume

To rerun the current tighter continuation **from the original archived completed multistart results**, choose a new destination. From `Code`:

```sh
python3 10_Section7.py estimate-joint --workers 4 \
  --refine-from "$PWD/../Logs/joint_estimation_2026-11-22/pre_continuation/results" \
  --output-dir /private/tmp/section7_joint_refit
```

To resume that same continuation after interruption, retain the same arguments and add `--resume`:

```sh
python3 10_Section7.py estimate-joint --workers 4 --resume \
  --refine-from "$PWD/../Logs/joint_estimation_2026-11-22/pre_continuation/results" \
  --output-dir /private/tmp/section7_joint_refit
```

For a fresh multistart run using the **current** tolerances, omit `--refine-from` and use another new destination:

```sh
python3 10_Section7.py estimate-joint --workers 4 \
  --output-dir /private/tmp/section7_joint_fresh
```

A fresh run follows the same objective and current algorithm, but it does not reproduce the historical sequence of looser starts followed by the archived continuation. The continuation command documents that sequence. Do not overwrite the canonical results merely to inspect the model. Resume checks apply to the exact sources, inputs, configuration, and checkpoint; hashes and floating-point exports may differ across software environments, so numerical agreement and provenance should be assessed explicitly.

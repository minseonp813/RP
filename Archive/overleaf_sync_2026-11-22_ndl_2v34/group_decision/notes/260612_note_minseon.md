## Outline by SJ
1. Introduction (SC)

2. Experiment and Data Collection (SC)

    -- Table 1: risk aversion measure and survey measures

3. Measurements 

  3.1 Consistency with utility maximization (SC & ES)

      -- Table 1: individual CCEI in the baseline
      -- A short description of individual and group CCEIs in the baseline study and the endline study

  3.2 Revealed preference distance and bargaining power (SC & ES)

* MS: these two feel like result thatn summary stats though. What about having a row in table 1?
      -- Figure 1: Graphical illustration of revealed preference distance (ES)
      -- Figure 2: CDFs of revealed preference distance

  3.3. Validation (MS & BH)

      -- Figure 3: Validation of revealed preference distance using survey data
      -- Figure 4: Validation of revealed preference distance using parametric simulation

4. Results

  4.1 Balance test for group formation (MS & BH)

     -- Table 1 (balance test)

  4.2 Rationality (ranking?) effects on preference aggregation (MS & BH)

     -- Table 2: rationality effects on preference aggregation using I_ig
     -- Figure 5: Shapley decomposition

  4.4 Heterogeneity effects (MS & BH & all)

     -- Table 3 (or figure): Random forest method for heterogeneity treatment effects

5. Discussions

  5.1 Preference distance using a simple measure of risk aversion (아래와 같은 normalized distance를 사용하는 것은 어떨까요?) (All)

     --  d(RA_i, RA_g) = ((RA_i - RA_g)^2)/((RA_i - RA_g)^2 + (RA_j - RA_g)^2) 이렇게 측정을 하면 revealed preference distance와도 비슷한 맥락에서 비교해 볼 수 있지 않을까 싶습니다. 어떤가요?

     -- 이 척도는 rationality violations 등의 noises를 preference로 다루는 한계가 있음. 그럼에도 불구하고, 이 척도를 사용해서, Table 2의 결과가 replicate 되는지?

     -- Table 3: rationality effects on preference aggregation using d(RA_i, RA_g)

  5.2 Illustrative cases (SC) -- 이 섹션은 부록으로 빼도 좋을 듯 합니다?

     -- Figure 6: selected cases for individuals and groups

  5.3 Rationality extension (SC & MS & BH)

     -- Table 4: collective CCEI

  5.4 Procedural heuristics: taking turns? (all)

6. Conclusion 



## Keeping track of Min's thoughts
#1. What should be our framing about having endline experiment? 
   - How much to emphasize baseline-endline difference? 
   - Another benefit is that we can control for individual FEs
   Depending on how we want to frame it
   - (1) Super small attrition is another thing to highlight potentially
   - (2) We should say something about the fact that causality does not deal with compensating differential but being able to include individual FE gets at it better
   - (3) We also would want to show the variation in higher CCEI within the same pair and discuss potential source of it. then also discuss the fact that std error gets bigger by almost two times (which makes sense).
      - Diagnostic table from `2_1_ccei_change_sources.do` (no class fixed effects; standard errors clustered by class):

        | Variable | Change in CCEI | Change in Higher CCEI | Change in CCEI | Change in Higher CCEI |
        |---|---:|---:|---:|---:|
        | Male | 0.034** | 0.020 | 0.038** | 0.024 |
        |  | (0.010) | (0.032) | (0.011) | (0.032) |
        | Height | -0.000 | 0.001 | -0.000 | 0.001 |
        |  | (0.001) | (0.002) | (0.001) | (0.002) |
        | Math Score | 0.001 | -0.007 | 0.004 | -0.001 |
        |  | (0.003) | (0.013) | (0.004) | (0.013) |
        | Outgoing | 0.008 | -0.010 | 0.007 | -0.010 |
        |  | (0.005) | (0.022) | (0.005) | (0.022) |
        | Opened | -0.003 | 0.007 | -0.004 | 0.006 |
        |  | (0.005) | (0.020) | (0.005) | (0.020) |
        | Agreeable | -0.000 | -0.031 | 0.002 | -0.028 |
        |  | (0.006) | (0.021) | (0.006) | (0.020) |
        | Conscientious | 0.001 | -0.012 | -0.000 | -0.012 |
        |  | (0.005) | (0.022) | (0.005) | (0.022) |
        | Stable | -0.009 | 0.003 | -0.009 | 0.002 |
        |  | (0.006) | (0.023) | (0.006) | (0.023) |
        | Out-degree | 0.001 | -0.005 | 0.000 | -0.000 |
        |  | (0.002) | (0.008) | (0.002) | (0.009) |
        | In-degree | 0.003 | 0.002 | 0.003 | 0.001 |
        |  | (0.002) | (0.007) | (0.002) | (0.007) |
        | Change in Math Score |  |  | 0.007+ | 0.015 |
        |  |  |  | (0.004) | (0.011) |
        | Change in Out-degree |  |  | -0.001 | 0.010 |
        |  |  |  | (0.002) | (0.009) |
        | Change in In-degree |  |  | 0.002 | 0.003 |
        |  |  |  | (0.003) | (0.010) |
        | Constant | 0.027 | -0.006 | 0.019 | -0.031 |
        |  | (0.100) | (0.397) | (0.100) | (0.397) |
        | N | 1304 | 1304 | 1286 | 1286 |
        | R-squared | 0.019 | 0.003 | 0.024 | 0.005 |
   After a decision, should revisit section 4.2

#2.Main message is individual CCEI matters? or it matters the most?: it should be the former


- where to put RA description? (add why at the end of the paragraph)


## Done
Section 2&3
#1. Added a mention of the experimental-interface screenshot in the experimental-design section, pointing readers to the appendix figure.
#2. Moved the CDFs of revealed preference distance and the case studies out of the measurement discussion and into the results/appendix material, since these are more about empirical patterns than the measure itself.
#3. Instead, added summary stats of preference distancemeasure in table 1 along with CCEI. Also added an appendix histogram to highlight that there's enough dispersion.
#4. Updated the survey-benchmark text and figure note so the two panels are described as separate questions; clarified that Panel B uses pairs with high preference disagreement, defined by $|RA_i-RA_j|$ at or above the sample median.
#5. Toned down Section 3.3 by reframing the parametric simulation as a benchmark, moving the simulation figure to the appendix, and expanding the appendix figure note with the simulation details.
#6. Revised the CCEI summary paragraph to describe means and dispersion without emphasizing baseline-endline increases; added concise benchmarks to prior individual CCEI studies and the group revealed-preference paper by Gonzalez-Jimenez and Mueller.
#7. Added individual and group risk-aversion rows to Table 2, added Table 2 notes, cleaned the remaining measurement-section placeholders, and added two sentences summarizing the risk-aversion statistics at the end of the Risk Aversion subsection. Updated Appendix Figure A4 to show one pooled histogram of the bargaining index across baseline and endline.

Section 4
#1. Revised the balance-test text to match the simpler specification and corrected the table note to report pair-level sample sizes: 652 pairs, or 642 pairs for math score and Big Five regressions.
#2. Rebuilt Figure 3 as two TeX subfigures: a pooled lower- versus higher-CCEI bar chart of mean $I_{ig}$ with 95\% CIs and a difference bracket, followed by the original empirical CDF panel; updated the surrounding text to match the new figure.
#3. added FE specification
#4. Moved the Shapley decomposition to the appendix and toned down the main text: the results section now emphasizes that the Higher CCEI coefficient remains stable after observed controls, while the Shapley decomposition is described as descriptive supporting evidence.
#5. Updated the $d(RA_i, RA_g)$ robustness table to follow the four-column structure of Table 4, regenerated Panel B of the appendix CDF figure using group-level CCEIs, added notes to Figure 3, and made minor grammar/flow edits in Section 4.2.
#6. Updated the rationality-extension table to a four-column structure: CCEI variables only, plus student/friendship controls, plus RA controls, and then pair fixed effects. Revised the surrounding text to match the new specification.

Main message: 
1. individual rationality is a v important source of individual influence in group deliberation

- not explained by the correlation between individual rationality and other characteristics
- if rationality changes then influence follow that
- different measures give the same answer

2. some suggestive evidence that social context matters. environment in which communication is easier makes the first pattern stronger. 


# TODO
#2. Endline results somewhere: But I want to check if this is all driven by boys' having larger bargaining power when they have higher CCEIs
#3. Add the identification argument for FE results in the intro




# TODO.
Writing should make it clear that what we interpret as causal and what not



SJ: how much do we want to push our index as "bargaining power" index?
Make it clear that our group is dyad?
we should discuss the role of panel structure better


Attrition due to undefined measurement cases. Add it to the appendix
Make it clear that our group is dyad
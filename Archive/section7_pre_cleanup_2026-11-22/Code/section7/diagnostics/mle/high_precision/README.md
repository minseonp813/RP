# High-precision individual MLE audit

High precision means r >= 9,990 (the existing upper-bound flag). There are 507 member-waves from 397 people; 110 people are high in both waves.

High r is not itself a problem. Repeated choices close to the fitted utility optimum, including a stable cheap-corner or midpoint rule, can legitimately give a high precision estimate.

Among these 507 member-waves, 99 choose the cheaper-security corner in all 18 rounds, 121 choose a corner in every round, and 357 also have rho near its lower bound. Which corner is chosen matters for consistency with the symmetric expected-utility model.

Of these 507 member-waves, 302 have at least one strictly FOSD-dominated raw choice and 205 have none. The violating high-r waves belong to 272 distinct people.

With two equally likely states, a raw FOSD violation buys more payoff in the strictly more expensive security. Swapping state payoffs preserves the payoff distribution at a lower cost, permitting a strict improvement. This differs from componentwise dominance and from GARP/CCEI. The sign test uses raw integer KRW amounts, without snapping choices. Model-grid counts are reported separately.

Violation size matters: the median raw violation among high-r choices has a payoff imbalance of 25 KRW and a state-swap saving of 0.401% of expenditure. The summary includes 1%, 5%, and 10% swap-saving thresholds and a more-than-60%-of-payoffs-in-the-expensive-state criterion.

Posterior tremble probability is (.02/101) divided by the fitted choice probability. This is a model-based responsibility, not an observed classification. A high-r fit can accommodate an unlikely choice through the tremble mixture. Small violations may instead receive high probability from the random-utility component. The finite model grid can omit a continuously feasible dominating choice.

Counts show association, not that dominated choices caused a large r. No counterfactual re-estimation was performed.

## Files

- [Member-wave roster](high_precision_member_waves.csv): all high-r IDs/waves, estimates, CCEI, and choice-pattern counts.
- [Person roster](high_precision_people.csv): unique IDs with the number of high-r and violating waves.
- [Round-level audit](high_precision_choices.csv): raw choices, dominance/severity flags, grid checks, and tremble responsibilities.
- [Summary by subgroup and high-r threshold](summary.csv).
- [Summary and source fingerprints](summary.json).
- [Generation script](../../audit_high_precision.py).

Equal-payoff and budget-midpoint counts allow 1 KRW of rounding per payoff; all-corner and cheap-corner counts use exact zero payoffs. These are distinct choice rules.

From Code with the Section 7 environment active:

    python section7/diagnostics/audit_high_precision.py

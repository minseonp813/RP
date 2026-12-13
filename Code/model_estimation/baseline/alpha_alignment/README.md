# Empirical alignment against estimated collective weights

Weights use the latest five-parameter joint MLE for each pair and wave:

    alpha_i = r_i^phi / (r_i^phi + r_j^phi), alpha_j = 1-alpha_i.

The member orientation follows the estimated pair's sorted IDs. Both members enter once per wave. The 60 phi-flat pairs have exactly equal estimated precisions, so their weights are .5 independently of phi. All observations with defined distance remain in the plot, including exact alpha=.5.

No group choices are simulated for these plots. The joint MLE uses each pair's actual 36 individual and 18 collective choices. Alpha is then calculated from those estimates and matched to observed alignment.

Observed distances are the same CCEI distances used by analyses 06–09, from data/panel_individual.dta: I = I_ccei = Ihat_ig; Istar_ccei = I-M_ccei. The single panel uses .5-Istar. Adjusted alignment is not bounded by [0,1]; all its observations are retained in the calculations. The displayed y-axis runs from 0 to 1.

The plot retains 2,560 member-waves; 48 have undefined observed distances and 774 otherwise-defined rows have exact alpha=.5. Only undefined distances are excluded from binning and regressions. Actual undefined distances are not imputed.

The horizontal axis is alpha; the vertical axis is observed alignment.

| Alignment y | Points | Correlation | Linear fit (x = alpha) |
|---|---:|---:|---|
| Revealed-preference alignment | 14 | 0.3239 | y = 0.3720 + 0.2561 x |

Bins target 20 quantiles of alpha on the full Table 3 sample, including exact alpha=.5. Ties remain together and duplicate cutpoints are removed. Coordinates are within-bin means; binned_mapping.csv gives the counts and boundaries. mapping_summary.csv also reports separate-wave results.

Dotted reference lines are at x=.5 and y=.5; the linear fits are black. Hollow red diamonds mark higher-CCEI mean alignment and filled red diamonds mark lower-CCEI mean alignment. The diamonds use the simple mean distances in Figure 4(a), calculated from all 2,560 member-waves with defined alignment, including exact alpha=.5. Their y coordinates are .5 minus those distance means. CCEI ties count as higher. Each diamond is placed on the pooled fitted line: x=(mean alignment-intercept)/slope. These x coordinates are alignment-matched weights, not the groups' actual mean estimated weights. alignment_markers.csv records both coordinates.

These are descriptive fits using the same collective choices in the estimated weights and observed alignment. They are not an independent validation of the model. Complementary member observations imply pooled means of .5. No standard errors or confidence intervals are reported; the linear relation is a fitted approximation.

Run from Code: `python section7/joint_estimation/plot_alpha_alignment.py`.

[Plot](alpha_alignment.pdf) · [Member weights](member_weights.csv) · [Bin means](binned_mapping.csv) · [Summary](mapping_summary.csv) · [CCEI alignment markers](alignment_markers.csv) · [Provenance](metadata.json)

# Table 4 and parameter appendix

From `Code`, run `python3 10_Section7.py table4` and
`python3 10_Section7.py parameters`.

Table 4 uses the current joint precisions and preserves the Section 5 sample,
controls, fixed effects, clustering, log-ratio standardization and significance
convention. It reports overall centered R-squared, including fixed effects. Its fragment is `tables/tab_precision_table3_joint_compact.tex`;
numeric coefficients and metadata are in `estimation/`. The parameter figure
and summary table are in `appendix/`.

`verify_joint_table4.R` independently reconstructs the six regressions with
R/fixest, including the Python finite-sample covariance correction. Run from
`Code` with `Rscript section7/joint_estimation/table4/verify_joint_table4.R`.
Current package verification is in `../validation/validation.json`.

The manuscript source is the separately maintained
`Dropbox/OverleafGit/Group Decision/main_v4.tex`, with its Section 7 appendix
in `section7_v2_appendix.tex`. The superseded working outline is archived.

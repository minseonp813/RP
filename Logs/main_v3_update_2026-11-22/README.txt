Draft refresh — 22 November 2026

Updated Table 2, Table 4, Figure 8 and their related manuscript discussion in
main_v3.tex and intro_v2.tex. Changed numeric table entries and revised prose
are wrapped in \textcolor{red}{...}. The figure is replaced by the latest plot.

Inputs and generation
- Corrected CEIV input: TalkFile_ceiv_fresh_3dp.csv.
  SHA256: 29aae989dca9a7f26507c887cfb6f94caf85b35c945b1a4ca8909f3e9834ab27
  Its contents match the previously validated double-extension input.
- Re-ran 06_Tables_Main.do in an isolated validation workspace.
- Reused the completed fresh MM simulation outputs whose inputs and source
  hashes were already verified. Re-ran Section 7 analysis and Figure 8 generation.
  The full simulation and the raw-data preparation pipeline were not re-run.
- analyze_C.py now reads current Table 4 coefficient targets instead of stale
  hardcoded targets. Section 7 documentation records the required run order.
- Figure 8 calibration: phi=0.294258709834; higher-CCEI weight=0.6436184718554818.
- Revised interpretation describes simulated average relationships and removes
  unsupported within-pair guarantees and stale diagnostic quantities.

Verification
- Removing red wrappers makes both draft tables byte-identical to the latest
  clean generated table fragments: 6 changed numeric spans in Table 2 and
  22 changed spans in Table 4.
- Independent numeric/provenance review passed for tables and Section 7 text.
- PDF compilation succeeded. The 82-page PDF was visually reviewed on affected
  pages; no overfull boxes. Existing unrelated undefined references/citation
  remain; no new reference warnings were introduced (see latex_warnings.json).
- Scoped git diff --check passed.
- Six final draft files were synced to the separate Group Decision folder;
  source/assets/PDF hashes match the RP/Overleaf copy. Existing unrelated
  changes were preserved. No commits or pushes were made.

Records
- before/: original files, including the external independently rebuilt PDF.
- update_state.json: before/after hashes and synchronization verification.
- text_changes.json: targeted prose edits.
- *_generation.log / section7_analysis.log / compile.log: execution records.
- rendered/: final affected-page visual checks.

Unrelated placebo appendix figures, ML results and A9 outputs were not updated.

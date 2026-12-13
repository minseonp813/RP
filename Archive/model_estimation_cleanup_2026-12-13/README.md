# Model estimation cleanup, December 13, 2026

`initial_fit/` is the unchanged snapshot from `Code/model_estimation/initial_fit`, before the completed fits were polished. It is not an input to the current reporting, audit, comparison, or estimation stages.

The snapshot retains the original checkpoint, parameter exports, optimizer starts, configuration, and metadata. Its configuration also records the input paths from before `section7_no_tremble` was renamed to `model_estimation`. Historical `initial_snapshot` fields in the current fit metadata still refer to that original location; this archive is its current location.

`manifest.json` records the SHA-256 of every archived file, the generated items removed from the active folder, and the numerical comparison exports used to check regeneration. Current estimates, baseline inputs, validation evidence, adoption records, and the original estimation/polishing logs remain in `Code/model_estimation`.

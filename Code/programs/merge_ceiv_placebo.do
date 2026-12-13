* Attach the same-wave CEIV placebo benchmark to the pair-wave analysis sample.
tempfile ceiv_placebo
preserve
    import delimited "CEIV_calculation/results/placebo/ceiv_placebo_mean.csv", ///
        stringcols(1) asdouble clear
    keep group_id post n_donors ceiv_placebo_mean
    isid group_id post
    assert _N==1304 & n_donors==651 & inrange(ceiv_placebo_mean,0,1)
    save `ceiv_placebo'
restore
merge 1:1 group_id post using `ceiv_placebo', ///
    keepusing(ceiv_placebo_mean) assert(match) nogen

# Solver runtime

The native distributions described here belong to the local replication bundle
and are excluded from Git. Source checkouts need native R packages and Z3 on all
platforms, including Apple Silicon; use the preflight below to check them.

The archived Z3 5.1.0 executable in `macos-arm64/bin/` runs on Apple Silicon. Both solver checks use this executable. The primary calculation selects arithmetic engine 6, and the upper-bound check selects engine 2. Z3 links to the operating system’s libc++ and libSystem.

The `macos-arm64/R-library/` directory contains the archived R package `gmp` version 0.7-5.1 for exact rational arithmetic. Its native library targets the CRAN arm64 R 4.6 framework. The working configuration on this Mac also uses the installed R packages `haven` 2.5.5 and `jsonlite` 2.0.0.

From the replication package root, run the preflight with the following command. It checks both Z3 engines on feasible and infeasible examples and verifies the feasible rational witness exactly.

```sh
Rscript --vanilla tests/check_runtime.R
```

On other systems, install native R packages `haven`, `gmp` and `jsonlite` and the platform’s Z3 executable. Set `Z3_BINARY` to its full path. Set `COLLECTIVE_R_LIB` if the R packages use a private library. These environment variables also allow testing other local installations with the same preflight.

[ARCHIVE_CONTENTS.tsv](ARCHIVE_CONTENTS.tsv) records the Z3 executable and every included GMP package file against `RP_compress_20261202.zip` using SHA-256. The archived Z3 wheel identifies its license as MIT. The bundled R package's DESCRIPTION records its authorship and GPL version 2 or later. The [license directory](licenses/) includes both notices.

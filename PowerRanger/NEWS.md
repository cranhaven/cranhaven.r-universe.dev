# PowerRanger 0.1.2

* Resubmission to CRAN.
* Replaced `\dontrun{}` with `\donttest{}` in the examples of the documentation, as requested by CRAN.
* Fixed the examples of `init_essai()`, `rand()` and `corresp()`: the `ennov` circuit requires `strat_vars`, and the examples now write their output files to `tempdir()`.
* `rand()` and `corresp()` no longer create `df_randomisation` / `df_correspondance` in the calling environment. Use the returned data frame instead, e.g. `df <- rand(...)`.
* `ss_report()` gains a `chemin` argument to choose the output directory, and its example now writes to `tempdir()`.

# PowerRanger 0.1.1

* Resubmission to CRAN.
* Added an explicit Maintainer field.
* Added references describing the methods used in the package.
* Replaced unnecessary \dontrun{} examples.
* Removed unwanted console output.

# PowerRanger 0.1.0

* Initial CRAN submission.

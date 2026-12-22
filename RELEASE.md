# Maintainer checklist for the GitHub release

1. Confirm permission to publish, the repository owner, author details and a
   maintainer email suitable for public display. Replace both placeholder
   addresses in DESCRIPTION. Choose an authorized software license and update
   LICENSE and the License field of DESCRIPTION together.
2. Confirm the version in DESCRIPTION and CITATION.cff. Add the repository
   URL to both and the issue tracker to DESCRIPTION. Check the method reference.
   Keep research data, study-specific code and personal files outside this
   repository. Review tracked files and history before making the repository public.
3. Run `Rscript --vanilla tools/preflight.R` in the project directory.
   Check the reference and prediction tests, then try START_HERE.R.
   From the parent folder use the commands below. Review errors, warnings
   and notes in the R package checks workflow on GitHub as well.

```sh
R CMD build BARSfit
R CMD check --no-manual BARSfit_0.4.0.tar.gz
R CMD INSTALL BARSfit_0.4.0.tar.gz
Rscript --vanilla BARSfit/inst/examples/eight.R
```

4. Compare all eight endpoint estimates against independent likelihood fits
   on authorized systems. Check the coefficient scale, reference values and
   scoring rules. Verify which release was used in the manuscript.
5. Update the README to reflect the actual release status. After approval,
   make the repository public, then enable it in the Zenodo GitHub integration
   before publishing a GitHub release. Tag the checked commit with its version
   (for example, v0.4.0). Attach the R-built source archive if desired.
6. Check the Zenodo record, authorship, license and archived files. Use the
   DOI for the specific version used in the analysis. Cite the BARS method
   separately. For a future CRAN submission, review the current
   [CRAN policies](https://cran.r-project.org/web/packages/policies.html).

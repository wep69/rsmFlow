# Installation and local validation: rsmFlow 1.0.0

Requires R >= 4.2.0. See DESCRIPTION for Imports and Suggests. Install the optional packages needed for the selected workflow; the strict release gate requires all Suggests.

This archive is a source snapshot, not an R CMD build artifact. Extract it and open a terminal in the `rsmFlow` directory. On Windows 11 ensure Rscript and R are on PATH and install a compatible Rtools if dependencies require compilation.

```powershell
Rscript --vanilla scripts/VALIDATE_MODERNIZATION.R
```

After a successful build/check, install the versioned tarball created in `validation/modernization-*` in a clean library. Do not install from an unrelated GitHub branch when validating this snapshot. In R use `library(rsmFlow)` and `packageVersion("rsmFlow")` to confirm the version. Then run, from the source root:

```powershell
Rscript --vanilla scripts/VALIDATE_DOCS_10B.R
```

This parses extracted R chunks and renders all current source vignettes (thirteen in this snapshot, including the hierarchical ANOVA chapter) with main examples enabled, records warnings/errors and checks installed public help. Supplementary recipes are not executed by default; graphics and exporters have dedicated gates. Requires knitr, rmarkdown and Pandoc. The other validators in scripts/ (including AUDIT_PHASE08.R and AUDIT_PHASE09.R) test scientific and graphical workflows after installation. Review every warning, NOTE and numerical result. No validation success is asserted until actual execution. Preserve session information and logs.

Do not regenerate grouped Rd files and NAMESPACE in the original tree; use a copy and compare generated changes before acceptance.

## Teaching-material example (10C)

From the extracted source root, install the exact snapshot and run `Rscript --vanilla scripts/VALIDATE_MATERIALS_10C.R`. The example requires ggplot2 >= 3.4.0 and openxlsx for the graphical/table gate. Inspect the generated artifacts and logs separately.

## Shiny and final gates

From the source root after installation, run `Rscript --vanilla scripts/VALIDATE_SHINY_10D.R validation/shiny10d` with a fresh output path. See `docs/10E/RELEASE_GATES.md` for outstanding gates. The 10E HTML reading editions are not substitutes for R vignette renders.

## Windows 11 diagnostic kit (11A)

Use the external Windows kit and follow `docs/11A/VALIDACAO_WINDOWS11.md`. It checks the snapshot hash, creates a fresh source copy and library, and collects diagnostic evidence without approving a release.

Use the 11C local kit for the mandatory two-stage release checks.

# QuickStats — statistical analysis in your browser

**[quickstats.tools](https://quickstats.tools/)** runs real R in your browser through WebAssembly. Open a dataset, fit a model, and download publication-ready tables, ggplot2 figures and the R code that reproduces them. Nothing is installed and your data never leaves your device.

<p align="center">
  <a href="https://quickstats.tools/"><img src="assets/readme/quickstats-walkthrough.gif" width="900" alt="Walkthrough of QuickStats: linear regression results, a forest plot, a ROC curve, Cox regression, a Kaplan–Meier curve, Table 1, the methods text and the download panel"></a>
</p>

## Why QuickStats?

- **No installation.** R 4.4.1 loads in the page and is ready within seconds.
- **Private by design.** Analyses run locally; datasets are never uploaded.
- **Real R, not a re-implementation.** Estimates come from `stats`, `survival`, `MASS`, `nlme` and `lme4`.
- **Reproducible.** Every result can be downloaded as an R script that regenerates the estimates, figures and tables on your own machine.
- **Built for reporting.** Forest plots, Word tables and a methods paragraph are produced alongside each analysis.

## Supported analyses

| Analysis | Effect measure | R function |
| --- | --- | --- |
| Table 1 · participant characteristics (up to six groups), with optional overall column and p-values | Summaries with missingness | `stats::wilcox.test()`, `kruskal.test()`, `chisq.test()`, `fisher.test()` |
| Linear regression | Mean difference | `stats::lm()` |
| Logistic regression, with ROC curve and AUC | Odds ratio | `stats::glm()` |
| Modified Poisson regression | Risk ratio | `stats::glm()` with robust SE |
| Poisson regression, with optional exposure offset | Count or rate ratio | `stats::glm()` |
| Negative binomial regression | Rate ratio | `MASS::glm.nb()` |
| Kaplan–Meier survival | Survival and numbers at risk | `survival::survfit()` |
| Cox regression, with proportional-hazards checks | Hazard ratio | `survival::coxph()` |
| Linear mixed model · random intercept | Mean difference | `nlme::lme()` |
| Logistic mixed model · random intercept | Odds ratio | `lme4::glmer()` |
| Linear regression with multiple imputation (experimental) | Mean difference | pooled by Rubin's rules |

Options include model-based, robust (HC1) or cluster-robust (CR1) standard errors, crude versus adjusted estimates, an interaction term, variance inflation factors, eligibility filters and side-by-side model comparison.

## Data you can open

CSV and other delimited text (`.csv`, `.tsv`, `.txt`, `.tab`, `.psv`, `.dat`), Excel (`.xlsx`, `.xls`), Stata (`.dta`), SPSS (`.sav`, `.zsav`, `.por`), SAS (`.sas7bdat`, `.xpt`) and R data files (`.rds`, `.rda`, `.RData`), up to 50 MB. A synthetic 300-participant trial is built in for trying things out.

## What you can download

- **Tables** as Word (`.docx`) or CSV, or copied to the clipboard.
- **Figures** as SVG, PNG or a ggplot2 PDF: forest plots for every model, plus ROC, calibration, residual, Q–Q, rootogram, Kaplan–Meier, cumulative incidence and proportional-hazards plots where they apply.
- **A report** as Word, HTML or plain text, with a drafted methods paragraph.
- **Reproducible R code** that rebuilds the estimates, the ggplot2 figures and the Word tables (using `flextable` and `officer`).
- **One ZIP** containing all of the above, the analysis settings and the analysed data.

## Screenshots

| Results | Forest plot |
| --- | --- |
| ![Model estimates table for a linear regression](assets/readme/screenshot-results.png) | ![Forest plot of hazard ratios from a Cox regression](assets/readme/screenshot-forest.png) |
| **Kaplan–Meier curve** | **ROC curve** |
| ![Kaplan–Meier survival curves by trial arm with numbers at risk](assets/readme/screenshot-kaplan-meier.png) | ![ROC curve and AUC for a logistic regression](assets/readme/screenshot-roc.png) |
| **Table 1** | **Downloads** |
| ![Table 1 of participant characteristics by trial arm](assets/readme/screenshot-table1.png) | ![Download panel offering tables, plots, report and R code](assets/readme/screenshot-downloads.png) |

<p align="center"><img src="assets/readme/screenshot-mobile.png" width="300" alt="QuickStats on a phone, showing model estimates as cards"></p>

## Quick start

**Online:** open [quickstats.tools](https://quickstats.tools/), choose *Open data* (or use the built-in trial), pick an analysis and select *Run in R*.

**Locally:** the site is static files, so any web server will do.

```bash
git clone https://github.com/jimbono4-cpu/quickstats.git
cd quickstats
python -m http.server 8080 --bind 127.0.0.1 --directory docs
# then open http://127.0.0.1:8080/
```

Opening `docs/index.html` directly from disk will not work, because browsers block WebAssembly and module loading from `file://` pages.

## Deployment

The site is hosted on GitHub Pages at the custom domain in `docs/CNAME`.

1. Commit changes under `docs/` and push to `main`.
2. The *Deploy to GitHub Pages* workflow (`.github/workflows/pages.yml`) publishes the `docs/` folder. There is no build step.
3. Check the run under the repository's *Actions* tab, then reload the live site.

To roll back, revert the release commit on `main` (`git revert <sha>` and push), or reset `main` to a known-good commit or tag; the workflow redeploys automatically.

## Repository layout

| Path | Contents |
| --- | --- |
| `docs/` | The published website: the app (`index.html`, `*.js`, `style.css`), the WebR runtime (`webr/`), R package archives (`packs/`), guide pages, `sitemap.xml` and `robots.txt` |
| `docs/classic/` | The previous Shiny-based version, still available at [quickstats.tools/classic/](https://quickstats.tools/classic/) |
| `shinylive-app/`, `tests/`, `post-export.*` | Source and tooling for the previous version |
| `assets/readme/` | Images used in this README |

## Technical details

- **Runtime:** [WebR](https://docs.r-wasm.org/webr/latest/) 0.4.2 (R 4.4.1 compiled to WebAssembly), served from this site with no external requests for computation.
- **R packages:** ggplot2, survival, nlme, lme4, MASS, readxl and haven, loaded on demand so the first page stays light.
- **Interface:** plain HTML, CSS and JavaScript with no framework or build step. PapaParse reads delimited text and JSZip assembles Word and ZIP downloads.
- **Licences:** third-party notices are in `docs/webr/NOTICE.txt`, `docs/JSZip-LICENSE.txt` and `docs/PapaParse-LICENSE.txt`.

## Privacy

All computation happens in your browser. Data files are read locally and are not transmitted. The site records anonymous page views with GoatCounter and uses no cookies. See the [privacy page](https://quickstats.tools/privacy/).

## Citation

If you use QuickStats in your research, please cite it using the details in [CITATION.cff](CITATION.cff).

## License

MIT — see [LICENSE](LICENSE).

hypermodR
================

<picture class="cttir-readme-logo"><source class="cttir-logo-dark-source" media="(prefers-color-scheme: dark)" srcset="man/figures/logo-with-name-dark.png" /><img src="man/figures/logo-with-name.png" align="right" alt="hypermodR logo" width="120" height="139" /></picture>

Zenodo DOI reserved for the release: `10.5281/zenodo.24426396` (not yet
published).

[CTTIR](https://cttir.github.io/website/) · [Hyperspectral
imaging](https://cttir.github.io/website/projects/hsi-tissue-characterization/)
· [hyperloom](https://github.com/CTTIR/hyperloom)

hypermodR brings hyperspectral data, train-only preprocessing, grouped
modelling and explicit evaluation into one R workflow. It is development
software for research. Executable interfaces, technical qualification
and scientific validity are separate states. No clinical performance or
general instrument compatibility is claimed.

| Route | Current scope | Qualification boundary |
|----|----|----|
| R models | Grouped statistical, chemometric and conventional learning adapters | Synthetic tests; optional R engines require their packages |
| Data bridges | S4 datasets/sequences, S3 source conversion and bounded blocks | Synthetic and companion fixtures; camera profiles remain unqualified |
| Neural models | Package-owned trainable references and named upstream admission contracts | No named pretrained model scientifically qualified |
| Runtime setup | Explicit resolver, reviewed manifest, isolated installation and owned workers | Automated resolver: Linux x86_64 only; exact live smoke/parity required |
| Workbench | Local Shiny workflow using the same package API | Browser/accessibility qualification tracked separately |

## Install the development source

Use R 4.3.0 or later. From a checked-out source directory, install the
installer and vignette tools, then the package and its required
dependencies:

``` r
install.packages(c("remotes", "knitr", "rmarkdown"))
remotes::install_local(".", dependencies = NA, upgrade = "never",
                      build_vignettes = TRUE)
```

Building the installed articles requires Pandoc (also supplied by
RStudio). With `upgrade = "never"`, update an already installed
dependency explicitly if it is older than the required version. Install
optional R engines only when needed. Loading hypermodR does not install
Python, download weights or start a server. The package is not presented
as a CRAN release. Read the installed runtime setup article with
`vignette("backends-and-installation", package = "hypermodR")`.

## Quickstart

The task is continuous response prediction from eight synthetic spectral
bands (500–850 nm, arbitrary radiometric units). Subjects are the
independent split units; the 96 spectra are repeated measurements from
12 subjects. This is one outer fold for illustration, not a selected
model or confirmation study. Scaling is learned on training rows only.
The held-out RMSE is reconstructed independently before an immutable run
is saved and read back.

``` r
library(hypermodR)
data <- hm_example(seed = 42L)
if (!isTRUE(all(
  methods::validObject(data), nrow(data@observations) == 96L,
  identical(data@bands$wavelength, seq(500, 850, length.out = 8L))
))) {
  cli::cli_abort("Example assertion failed.", class = "hm_example_error")
}
task <- hm_task("response", "regression", "spectrum", "subject_id")
splits <- hm_split(data, task, folds = 3L, inner_folds = 2L, seed = 7L)
fold <- splits$folds[[1L]]
if (!isTRUE(all(!length(intersect(
  data@observations$subject_id[fold$train],
  data@observations$subject_id[fold$test]
))))) {
  cli::cli_abort("Example assertion failed.", class = "hm_example_error")
}
workflow <- hm_workflow(
  task, hm_recipe(list(list(type = "scale"))),
  hm_model_spec("lm", task)
)
fit <- hm_fit(workflow, data, fold)
heldout <- hm_spectra(data, list(
  observation_id = data@observations$observation_id[fold$test]
))
prediction <- hm_predict(fit, heldout)
evaluation <- hm_evaluate(prediction, heldout$observations)
errors <- prediction$values - heldout$observations$response
expected_rmse <- sqrt(mean(errors^2))
if (!isTRUE(all(isTRUE(all.equal(unname(evaluation$metrics["rmse"]),
                                 expected_rmse))))) {
  cli::cli_abort("Example assertion failed.", class = "hm_example_error")
}
evaluation
#>       rmse        mae       bias
#> 0.10558376 0.08430486 0.03453047
uncertainty <- hm_bootstrap(evaluation, unit = "subject_id", draws = 20L,
                            seed = 9L)
if (!isTRUE(all(uncertainty$invalid_draws == 0L))) {
  cli::cli_abort("Example assertion failed.", class = "hm_example_error")
}
uncertainty$conditioning
#> [1] "fixed predictions; fitting and selection uncertainty excluded"
run <- tempfile("hypermodR-run-")
hm_save_run(list(
  fit = fit, prediction = prediction, evaluation = evaluation,
  uncertainty = uncertainty
), run)
restored <- hm_read_run(run)
if (!isTRUE(all(identical(restored$prediction, prediction)))) {
  cli::cli_abort("Example assertion failed.", class = "hm_example_error")
}
unlink(run, recursive = TRUE)
```

## Data, models and the workbench

`HMDataset` and `HMSequence` are formal S4 containers. `hm_spectra()`
and `hm_read_block()` are S4 accessors; `hm_as_dataset()` bridges
supported S3 sources. `hm_fit` and `hm_prediction` are S3 results with
standard print/summary and prediction methods. Camera brands do not
establish wavelength calibration. TIVITA profiles distinguish spectral
cubes, RGB and vendor displays; Cubert sequences retain frame identity,
explicit time and calibration declarations. See the [article
catalogue](https://github.com/CTTIR/hypermodR/blob/main/vignettes/README.md).

`hm_models()` exposes model identities and support status.
`hm_model_spec()` is the common constructor. Named upstream constructors
are `hm_htc()`, `hm_hyperfree()`, `hm_hypersigma()`, `hm_hypervision()`,
`hm_dual_stream_mhsi()`, `hm_spectralearth()` and `hm_spectralgpt()`. A
registry entry is not an executable or qualified model.
`hm_temporal_model()` declares causal package reference families. Stock
vLLM serves compatible language/vision models; it does not execute these
native HSI architectures.

### Open the Shiny workbench

Install the optional packages once and launch the local app in an
interactive R session.

``` r
install.packages(c("shiny", "bslib", "callr", "processx", "zip"))
hypermodR::hm_app()
```

Choose **Open synthetic example** to inspect 96 spectra from twelve
subjects. Review **Quality & geometry** and keep `subject_id` as the
grouping column in **Regions & task**. Bounded fitting jobs require
Linux with `taskset`, `prlimit` and `timeout`. Other hosts can inspect
data and prepare a configuration, then fit supported models directly
with `hm_fit()`. Automated runtime resolution requires Linux x86_64.

## Guides

Open the installed guides with `vignette(package = "hypermodR")` after
building the vignettes. Start with `vignette("cubert-video", package = "hypermodR")`
for a time course with missing slots. The links below open the runnable
source for each guide.

| Guide | What you will learn |
|----|----|
| [Grouped regression](https://github.com/CTTIR/hypermodR/blob/main/vignettes/hypermodR.Rmd) | Train a model, evaluate a held-out fold and read back a saved run. |
| [Shiny workbench](https://github.com/CTTIR/hypermodR/blob/main/vignettes/shiny-workbench.Rmd) | Review a source, configure a model and export results locally. |
| [Data exchange](https://github.com/CTTIR/hypermodR/blob/main/vignettes/data-and-interoperability.Rmd) | Connect datasets and sequences to package interfaces. |
| [TIVITA scans](https://github.com/CTTIR/hypermodR/blob/main/vignettes/tivita-workflows.Rmd) | Check the declared orientation of a synthetic measurement. |
| [Cubert video](https://github.com/CTTIR/hypermodR/blob/main/vignettes/cubert-video.Rmd) | Respect elapsed time and keep related frames together in evaluation. |
| [Interpretable models](https://github.com/CTTIR/hypermodR/blob/main/vignettes/interpretable-models.Rmd) | Examine band coefficients under a fitted preprocessing recipe. |
| [Machine learning](https://github.com/CTTIR/hypermodR/blob/main/vignettes/machine-learning.Rmd) | Use a grouped split for nearest-neighbour prediction. |
| [Validation](https://github.com/CTTIR/hypermodR/blob/main/vignettes/validation-and-reliability.Rmd) | Check classification scores and grouped uncertainty. |
| [Neural models](https://github.com/CTTIR/hypermodR/blob/main/vignettes/deep-and-foundation-models.Rmd) | Distinguish model declarations from executable adapters. |
| [Runtime setup](https://github.com/CTTIR/hypermodR/blob/main/vignettes/backends-and-installation.Rmd) | Inspect capabilities and review optional runtime requirements. |
| [Extensions](https://github.com/CTTIR/hypermodR/blob/main/vignettes/extending-hypermodR.Rmd) | Build a dataset adapter for a new class. |
| [Recorded sequences](https://github.com/CTTIR/hypervideoR/blob/main/vignettes/hypervideoR.Rmd) | Inspect original slots, missing frames and quality masks before analysis. |

## Scientific use and the Spectralverse programme

[Spectralverse](https://spectralverse-heidelberg.org) is the central
external reference programme:
[HeiPor](https://spectralverse-heidelberg.org/HeiPorSPECTRAL/) anchors
primary anatomy,
[xeno](https://spectralverse-heidelberg.org/xeno-spectral/)
species/perfusion development, and
[ManU](https://spectralverse-heidelberg.org/manuspectral/) separate
human admission. `hm_benchmark_protocol()` validates protocol metadata;
it does not supply data, grant rights or certify external validation.
Target outcome access, case/ROI support and native versus adapted
spectral tracks remain explicit.

Bootstrap intervals condition on fixed predictions and omit
training/selection uncertainty. Development, transfer and confirmation
claims require distinct independent units and admission evidence.
Missing-class draws remain invalid; model confidence is not an admitted
out-of-distribution detector.

Package-owned code uses the [MIT
licence](https://github.com/CTTIR/hypermodR/blob/main/LICENSE.md). Data,
external source, SDKs and weights retain their own terms. Review the
[contribution
guide](https://github.com/CTTIR/hypermodR/blob/main/CONTRIBUTING.md),
[architecture](https://github.com/CTTIR/hypermodR/blob/main/docs/architecture.md)
and [quality
requirements](https://github.com/CTTIR/hypermodR/blob/main/docs/quality-and-documentation.md).
Use `citation("hypermodR")` for the software citation; no publication
DOI is claimed.

## Branding

Editable R sources and regeneration instructions are in
[tools/branding](https://github.com/CTTIR/hypermodR/tree/main/tools/branding).

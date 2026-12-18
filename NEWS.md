# hypermodR (development version)

- `hm_transfer_fit()` fits a regularised spectral classifier with equal
  weighting by class and connected source component. `hm_predict()` withholds
  labels on empty and ambiguous sets. `hm_transfer_report()` shows risk,
  retention and whole-component inclusion together.

- `hm_external_split()` protects a fixed external assessment cohort and
  checks declared aliases across datasets. Fitting checks the identity
  records and partition again before using the retained development rows.

# hypermodR 0.1.0

- Documentation uses British English (`Language: en-GB`); code identifiers and argument names are unchanged.
- The citation files name the author as R. Heller.
- Anomaly ROC AUC avoids integer overflow in large positive/negative sample products. Scalar-task targets and predictions reject dimensioned columns before fitting or evaluation, preventing matrix columns from manufacturing observations; prediction identities and categorical class maps must also be vectors.
- Grouped splits connect overlapping source windows with a sorted sweep instead of comparing every pair of windows, so splits over many windows per source no longer take quadratic time.
- Runtime installation reports an `hm_platform_error` with the interpreter's own message when the pinned Python cannot create a copied virtual environment (for example the macOS framework build), instead of a bare process failure; the pip-configuration test skips on such interpreters.
- `plot()` for numeric predictions labels both axes (observation order and the predicted outcome), draws matrix outputs as one Okabe-Ito line per named output with a key above the plotting region (wrapped into columns and placed under any `main` title, also on logarithmic axes) instead of plotting the first two columns against each other. The workbench source preview uses the same colour-blind-safe series colours and a viridis band image, and the workbench plots render at 96 dpi so their axis labels stay legible.
- `hm_reliability()` compares predicted and reference labels as text, as `hm_evaluate()` does, so factor labels with different level sets no longer fail, and computes the coverage-risk table from sorted cumulative counts instead of scanning every case again for every confidence threshold.
- Anomaly average precision is computed from one sort of the scores instead of a pass over all cases per distinct score, and survival concordance accumulates comparable pairs per event instead of building several observation-by-observation matrices, so both metrics stay usable on spectrum-level data. Values are unchanged.
- `hm_spectral_library()` and the interpretable-models article state that the `beer_lambert` engine uses natural-log attenuation, so decadic coefficients such as tabulated molar extinction coefficients must be multiplied by `log(10)` before they are declared.
- `hm_bootstrap()` (and therefore `hm_compare()`) looks up each unit's rows once and relabels resampled copies in one vectorized step instead of scanning all observations for every sampled unit in every draw; the resamples are unchanged.

## CRAN preparation

* Every exported function now has a documented return value and an example.
  Examples that need optional R packages are guarded with
  `requireNamespace()`; examples that need an isolated Python runtime, a
  network checkpoint or a running model server are not run.
* Tests that start Python, R or HTTP worker processes, need `openssl` or are
  Linux-specific are skipped on CRAN.
* The random-number state is restored through an explicit `.Random.seed`
  binding, which removes the "assignments to the global environment" NOTE.
* Reworded the Description in complete sentences, declared the language,
  added `cran-comments.md` and an `inst/WORDLIST`.
* Updated the maintainer e-mail address to raban.heller@uni-ulm.de.
* Includes the unreleased 0.0.0.9001 changes listed below.

# hypermodR 0.0.0.9001 (development version, not released)

* Reject stale temporal partitions, incompatible radiometric prediction units,
  invalid survival inputs and misaligned named matrix outcomes. Reconstruction
  evaluation requires an explicit reference in the fitted output space.
  Refit legacy models lacking the new input-unit contract.
* Preserve selected-frame observations, tri-state masks and complete band
  metadata through hyperspectR conversion; reject stale content identities and
  hidden live state in persistent metadata.
* Align backend availability checks with startup integrity validation and
  stop owned workers after malformed responses. Ignore external pip configuration
  during explicitly requested environment setup.
* Update the CPU reference profile to Torch 2.13.0, NumPy 2.2.6 and setuptools
  84.1.0. Retire affected generated profiles and block automatic vLLM setup
  until a replacement is reviewed; existing runtime files remain preserved.
* Honour the workbench's 50 MiB upload limit, bind setup consent to the reviewed
  resolution, and show unsupported-platform restrictions before job submission.
* Make development installation and first use executable from a fresh session,
  repair packaged-document links, pin shared lint configuration and exclude
  Python bytecode caches from source distributions.

# hypermodR 0.0.0.9000

* Standardize the named v5 package logo across README, documentation pages
  and available application headers, with matching light and dark artwork.


* Added formal spectral/sequence data contracts, bounded access and explicit
  companion-package source bridges with synthetic conformance fixtures.
* Added grouped workflows, training-only recipes, statistical/chemometric and
  conventional model engines, nested tuning, explicit evaluation and conditional
  whole-unit uncertainty.
* Added immutable run readback, runtime metadata resolution, reviewed isolated
  installation, owned workers and explicit named upstream admission contracts.
* Added separate trainable neural/temporal reference implementations; named
  pretrained models, instruments and scientific transfer remain unqualified.
* Added a local Shiny workbench, eleven executable development articles and the
  shared themakR website template. Browser/platform acceptance remains separate.

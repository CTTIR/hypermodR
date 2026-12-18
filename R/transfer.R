#' Fit a source-only spectral classifier with grouped prediction sets
#'
#' @inheritParams hm_fit
#' @param task Classification [hm_task()] with unit `"spectrum"` and explicit
#'   grouping columns. Use globally scoped identities. A source ID without
#'   window limits must be a grouping column.
#' @param calibration Character observation IDs selecting whole independent
#'   source components for prediction set calibration. Keep these components
#'   out of preprocessing, model fitting and tuning.
#' @param alpha Desired miscoverage level in (0, 1). The rank applies to a
#'   whole new exchangeable component, conditional on the fitted classifier.
#' @param shrinkage Fraction in (0, 1] of the pooled within-class second
#'   moment replaced by its mean diagonal times the identity.
#' @param snv Apply a standard normal variate transform per spectrum before
#'   computing distances. This removes positive affine intensity variation
#'   and can also remove relevant signal.
#' @param aliases Optional verified links as in [hm_external_split()]. At
#'   fitting use only source links. At prediction supply any additional
#'   links concerning new observations. Links to the source stop prediction.
#' @param object A fit returned by `hm_transfer_fit()`.
#' @param newdata External spectra with matching band, unit and identity
#'   columns. Outcome labels are unnecessary and are ignored.
#' @param ... Reserved. Supply `aliases` by name.
#' @details
#' Fit on source data alone. Each class receives equal weight, then each
#' connected component contributing that class receives equal weight, then
#' each of its observations for the class. The same weights define the
#' pooled residual moment. Require at least two fitting components per
#' class. The class with smallest squared Mahalanobis distance wins, with
#' ties resolved in class map order.
#'
#' For each calibration component, take the largest squared distance to the
#' true class over its rows. With `m` calibration components the threshold
#' is the `ceiling((m + 1) * (1 - alpha))` ranked score, or infinity if the
#' rank exceeds `m`. Include every candidate within the threshold. Infinity
#' admits every class, so all rows abstain. Only singleton sets issue labels.
#'
#' The split conformal interpretation requires exchangeable whole components,
#' including their sampling protocols, and a frozen scoring rule. A domain
#' shift can invalidate it. Report empirical whole-component inclusion,
#' retention and risk together. Empty sets can flag unusual spectra but do
#' not diagnose their cause. This method cannot establish physical equivalence
#' of instruments. Review eligibility, response functions and quality before
#' supplying spectra.
#'
#' @return An `hm_transfer_fit` with fitted centres, covariance Cholesky
#'   factor, component scores, threshold, band contract, split and integrity
#'   hash. The fit retains source identifiers. Treat them as confidential.
#'   [hm_predict()] returns an `hm_prediction` with squared `distance` and
#'   logical `set` matrices, `decision`, `abstain` and `retained_label`.
#'   The `values` field always holds the nearest class, so [hm_evaluate()]
#'   evaluates all rows including withheld ones. Scores are not probabilities.
#' @examples
#' d <- hm_example()
#' ids <- d@observations$observation_id
#' source <- hm_spectra(d, list(observation_id = ids[1:80]))
#' external <- hm_spectra(d, list(observation_id = ids[81:96]))
#' task <- hm_task("class", "classification", "spectrum", "subject_id")
#' fit <- hm_transfer_fit(source, task, ids[49:80], alpha = .2)
#' result <- hm_predict(fit, external)
#' table(result$decision)
#' result$retained_label
#' hm_transfer_report(result, external$observations)$overall
#' @export
hm_transfer_fit <- function(
  data, task, calibration, alpha = 0.1, shrinkage = 0.1, snv = FALSE,
  aliases = NULL
) {
  if (!inherits(task, "hm_task") || !identical(task$type, "classification") ||
        !identical(task$unit, "spectrum")) {
    .hm_abort("Transfer requires a spectrum classification task.")
  }
  fraction <- function(x) {
    is.numeric(x) && is.null(dim(x)) && length(x) == 1L &&
      is.finite(x) && x > 0 && x <= 1
  }
  if (!fraction(alpha) || alpha == 1 || !fraction(shrinkage) ||
        !is.logical(snv) || length(snv) != 1L || !is.null(dim(snv)) ||
        is.na(snv)) {
    .hm_abort("Invalid transfer controls.")
  }
  d <- .hm_model_data(data)
  obs <- d$observations
  if (!is.character(calibration) || !is.null(dim(calibration)) ||
        !length(calibration) || anyNA(calibration) ||
        anyDuplicated(calibration) ||
        !all(calibration %in% obs$observation_id)) {
    .hm_abort("Supply unique source observation IDs for calibration.")
  }
  ids <- .hm_transfer_ids(obs, task)
  split <- hm_external_split(
    ids, task, ids$observation_id %in% calibration, aliases
  )
  train <- split$train
  cal <- split$test
  y <- obs[[task$outcome]]
  .hm_validate_target(y, task, nrow(obs))
  y <- as.character(y)
  classes <- sort(unique(y[train]), method = "radix")
  if (anyNA(y) || length(classes) < 2L || !all(y[cal] %in% classes) ||
        any(!nzchar(trimws(y)))) {
    .hm_abort("Fit at least two classes including every calibration label.")
  }
  x <- .hm_transfer_matrix(d, snv)
  model <- .hm_transfer_geometry(
    x[train, , drop = FALSE], match(y[train], classes),
    split$component[train], classes, shrinkage
  )
  scores <- .hm_transfer_distances(x[cal, , drop = FALSE], model)
  truth <- scores[cbind(seq_along(cal), match(y[cal], classes))]
  maxima <- vapply(split(truth, split$component[cal]), max, numeric(1))
  rank <- ceiling((length(maxima) + 1) * (1 - alpha))
  threshold <- if (rank > length(maxima)) Inf else sort(unname(maxima))[rank]
  model <- c(model, list(
    task = task, identities = ids, split = split, scores = maxima,
    threshold = threshold, alpha = alpha, shrinkage = shrinkage, snv = snv,
    band_map = d$band_map, unit = d$provenance$radiometric_unit,
    source_hash = .hm_hash(d)
  ))
  model$hash <- .hm_hash(model)
  structure(model, class = "hm_transfer_fit")
}

.hm_transfer_ids <- function(obs, task) {
  windows <- c("source_id", "window_start", "window_end")
  if (any(windows[-1L] %in% names(obs)) && !all(windows %in% names(obs))) {
    .hm_abort("Incomplete source window fields.", "hm_split_error")
  }
  if (all(windows %in% names(obs))) {
    for (field in windows[-1L]) {
      if (!is.numeric(obs[[field]]) || any(!is.finite(obs[[field]]))) {
        .hm_abort("Supply finite source window limits.", "hm_split_error")
      }
    }
  } else if ("source_id" %in% names(obs) && !"source_id" %in% task$groups) {
    .hm_abort("Group by source_id or provide window limits.", "hm_split_error")
  }
  fields <- unique(c(
    "observation_id", .hm_split_groups(obs, task),
    intersect(windows, names(obs))
  ))
  if (!all(fields %in% names(obs)) || task$outcome %in% fields ||
        any(vapply(obs[fields], function(x) !is.null(dim(x)), logical(1)))) {
    .hm_abort("Invalid grouping fields for transfer.", "hm_split_error")
  }
  ids <- obs[fields]
  rownames(ids) <- NULL
  ids
}

.hm_transfer_matrix <- function(d, snv) {
  if (any(!is.finite(d$values)) || !isTRUE(all(d$band_map$valid)) ||
        anyNA(d$band_map$wavelength)) {
    .hm_abort("Transfer requires finite spectra and available valid bands.")
  }
  .hm_scalar_character(d$provenance$radiometric_unit, "radiometric_unit")
  if (snv) .hm_apply_step(list(type = "snv"), d$values, NULL) else d$values
}

.hm_transfer_geometry <- function(x, label, component, classes, shrinkage) {
  p <- ncol(x)
  centres <- matrix(0, length(classes), p, dimnames = list(classes, NULL))
  moment <- matrix(0, p, p)
  for (j in seq_along(classes)) {
    rows <- which(label == j)
    g <- match(component[rows], unique(component[rows]))
    if (max(g) < 2L) {
      .hm_abort("Each class needs at least two independent fitting components.")
    }
    w <- 1 / max(g) / tabulate(g)[g]
    z <- x[rows, , drop = FALSE]
    centres[j, ] <- colSums(z * w)
    residual <- sweep(z, 2L, centres[j, ], "-")
    moment <- moment + crossprod(residual * sqrt(w)) / length(classes)
  }
  variance <- mean(diag(moment))
  if (!is.finite(variance) || variance <= 0 || any(!is.finite(moment))) {
    .hm_abort("No finite positive within-class variation.")
  }
  covariance <- (1 - shrinkage) * moment + diag(shrinkage * variance, nrow = p)
  root <- tryCatch(chol(covariance), error = function(e) {
    .hm_abort("Covariance factorisation failed. Increase shrinkage.")
  })
  list(centres = centres, root = root)
}

.hm_transfer_distances <- function(x, model) {
  centres <- model$centres
  distance <- matrix(0, nrow(x), nrow(centres),
                     dimnames = list(NULL, rownames(centres)))
  for (j in seq_len(nrow(centres))) {
    delta <- sweep(x, 2L, centres[j, ], "-")
    z <- forwardsolve(t(model$root), t(delta))
    distance[, j] <- colSums(z * z)
  }
  if (any(!is.finite(distance))) {
    .hm_abort("Nonfinite transfer distance.")
  }
  distance
}

#' @rdname hm_transfer_fit
#' @export
hm_predict.hm_transfer_fit <- function(object, newdata, ..., aliases = NULL) {
  rlang::check_dots_empty()
  identity <- object$hash
  model <- unclass(object)
  model$hash <- NULL
  if (!identical(identity, .hm_hash(model))) {
    .hm_abort("Transfer fit has changed.", "hm_integrity_error")
  }
  d <- .hm_model_data(newdata)
  x <- .hm_transfer_matrix(d, model$snv)
  if (!identical(d$band_map, model$band_map)) {
    .hm_abort("Transfer band maps differ.", "hm_band_mismatch")
  }
  if (!identical(d$provenance$radiometric_unit, model$unit)) {
    .hm_abort("Transfer units differ.", "hm_radiometric_mismatch")
  }
  target <- .hm_transfer_ids(d$observations, model$task)
  ids <- model$identities
  if (!setequal(names(ids), names(target))) {
    .hm_abort("Transfer grouping fields differ.", "hm_split_error")
  }
  combined <- rbind(ids, target)
  external <- seq_len(nrow(combined)) > nrow(ids)
  partition <- hm_external_split(combined, model$task, external, aliases)
  if (!is.null(aliases)) {
    known <- model$split$component
    rejoined <- split(known, partition$component[!external])
    if (any(vapply(rejoined, function(g) length(unique(g)) > 1L, logical(1)))) {
      .hm_abort("New source links require a fresh fit.", "hm_split_error")
    }
  }
  distance <- .hm_transfer_distances(x, model)
  rownames(distance) <- target$observation_id
  classes <- rownames(model$centres)
  nearest <- classes[max.col(-distance, ties.method = "first")]
  result <- hm_prediction(
    nearest, model$task, target$observation_id, class_map = classes,
    provenance = list(
      fit_hash = identity, split_hash = partition$hash,
      target_hash = .hm_hash(target)
    )
  )
  component <- partition$component[external]
  result$component <- match(component, unique(component))
  result$distance <- distance
  result$set <- distance <= model$threshold
  size <- unname(rowSums(result$set))
  result$decision <- ifelse(size == 0L, "empty",
                            ifelse(size == 1L, "single", "multiple"))
  result$abstain <- size != 1L
  result$retained_label <- replace(nearest, result$abstain, NA_character_)
  result$transfer_hash <- .hm_hash(result)
  result
}

#' Assess transferred prediction sets without discarding abstentions
#'
#' @param predictions Unmodified [hm_predict()] output from [hm_transfer_fit()].
#' @param reference External observation table with true labels and the exact
#'   identity columns, groups and order supplied at prediction.
#' @return List with an `overall` table and a `components` table. Retention
#'   is the fraction of singleton sets. Risk is the error fraction among those
#'   rows only, or `NA` if none are retained. Empty and multiple sets are
#'   counts. Set inclusion is the fraction of true labels inside their sets.
#'   Component inclusion gives equal weight to each connected component and
#'   requires inclusion for every row of that component.
#' @details Supply the complete external cohort in one prediction call.
#'   Grouping follows the identities and verified links used at prediction.
#'   Overall retention, risk, mean set size and set inclusion pool rows.
#'   A multi-label set can contain the truth without issuing any label.
#'   Even a singleton can be wrong under distribution shift.
#' @examples
#' d <- hm_example()
#' ids <- d@observations$observation_id
#' source <- hm_spectra(d, list(observation_id = ids[1:80]))
#' external <- hm_spectra(d, list(observation_id = ids[81:96]))
#' task <- hm_task("class", "classification", "spectrum", "subject_id")
#' fit <- hm_transfer_fit(source, task, ids[49:80], alpha = .2)
#' result <- hm_predict(fit, external)
#' hm_transfer_report(result, external$observations)$components
#' @export
hm_transfer_report <- function(predictions, reference) {
  p <- predictions
  if (!inherits(p, "hm_prediction") || is.null(p$transfer_hash)) {
    .hm_abort("Supply transfer predictions.")
  }
  signature <- p$transfer_hash
  p$transfer_hash <- NULL
  if (!identical(signature, .hm_hash(p))) {
    .hm_abort("Transfer predictions have changed.", "hm_integrity_error")
  }
  .hm_table(reference, "observation_id")
  ids <- .hm_transfer_ids(reference, p$task)
  if (!identical(p$provenance$target_hash, .hm_hash(ids))) {
    .hm_abort("Transfer identities have changed.", "hm_integrity_error")
  }
  n <- nrow(ids)
  y <- reference[[p$task$outcome]]
  .hm_validate_target(y, p$task, n)
  y <- as.character(y)
  if (anyNA(y) || !all(y %in% p$class_map)) {
    .hm_abort("Reference labels fall outside the transfer class map.")
  }
  included <- p$set[cbind(seq_len(n), match(y, p$class_map))]
  size <- rowSums(p$set)
  summarise <- function(rows) {
    kept <- rows[!p$abstain[rows]]
    data.frame(
      observations = length(rows), retained = length(kept),
      empty = sum(size[rows] == 0L), multiple = sum(size[rows] > 1L),
      retention = length(kept) / length(rows),
      risk = if (length(kept)) mean(p$values[kept] != y[kept]) else NA_real_,
      mean_size = mean(size[rows]), set_inclusion = mean(included[rows])
    )
  }
  overall <- summarise(seq_len(n))
  groups <- split(seq_len(n), p$component)
  parts <- do.call(rbind, lapply(groups, summarise))
  parts$component <- as.integer(names(groups))
  parts$all_included <- unname(vapply(groups, function(rows) {
    all(included[rows])
  }, logical(1)))
  overall$component_inclusion <- mean(parts$all_included)
  list(overall = overall, components = parts)
}

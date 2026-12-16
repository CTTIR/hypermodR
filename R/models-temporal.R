#' Declare a causal temporal reference
#' @param family Framewise, timestamp_mean, temporal_cnn, lstm, gru,
#' transformer or state_space.
#' @param task An hm_task.
#' @param parameters Explicit sequence and training declarations.
#' @details Use hm_fit with a temporal task and numeric frame features indexed
#' by sequence_id and strictly increasing timestamp in seconds within each
#' acquisition, clock and segment. For a prediction supply the complete
#' observed prefix. Each call resets the worker. Limit each group to 512
#' rows. Set option hypermodR.temporal_python to an existing interpreter
#' with CPU PyTorch and NumPy. Install the optional processx package.
#' Training uses Adam with epochs (default 10) and rate (default 0.001).
#' Loss averages mean squared errors equally across groups. Weights persist
#' as numeric arrays. Prediction requires the same PyTorch version.
#' @return An hm_model_spec with a separate package reference identity.
#' @examples
#' task <- hm_task("y", "temporal", "sequence", "subject_id")
#' spec <- hm_temporal_model("gru", task)
#' spec$model_id
#' spec$parameters
#' @export
hm_temporal_model <- function(family, task, parameters = list()) {
  family <- match.arg(
    family,
    c(
      "framewise",
      "timestamp_mean",
      "temporal_cnn",
      "lstm",
      "gru",
      "transformer",
      "state_space"
    )
  )
  parameters$causal <- TRUE
  parameters$pretrained <- FALSE
  hm_model_spec(
    paste0("temporal_reference:", family),
    task,
    parameters
  )
}

.hm_temporal_ids <- function() {
  paste0(
    "temporal_reference:",
    c(
      "framewise",
      "timestamp_mean",
      "temporal_cnn",
      "lstm",
      "gru",
      "transformer",
      "state_space"
    )
  )
}

.hm_temporal_input <- function(x, obs) {
  if (
    !is.matrix(x) ||
      !is.numeric(x) ||
      any(!is.finite(x)) ||
      nrow(x) != nrow(obs) ||
      !nrow(x) ||
      length(x) > 2e6 ||
      !is.character(obs$sequence_id) ||
      !is.numeric(obs$timestamp) ||
      any(!is.finite(obs$timestamp))
  ) {
    .hm_abort("Finite bounded features, sequence_id and timestamps required.")
  }
  if (
    "feature_end" %in%
      names(obs) &&
      (any(!is.finite(obs$feature_end)) ||
         any(obs$feature_end > obs$timestamp))
  ) {
    .hm_abort("Future feature window.")
  }
  if (
    "timing_quality" %in%
      names(obs) &&
      !all(obs$timing_quality %in% c("start", "ordered"))
  ) {
    .hm_abort("Resolve timing defects first.")
  }
  fields <- intersect(
    c("sequence_id", "acquisition_id", "clock_id", "segment"),
    names(obs)
  )
  if (anyNA(obs[fields])) {
    .hm_abort("Missing sequence identity.")
  }
  groups <- unname(.hm_clock_groups(obs))
  lapply(groups, function(i) {
    t <- obs$timestamp[i]
    if (length(t) > 512 || any(diff(t) <= 0)) {
      .hm_abort("Strictly ordered sequences of up to 512 rows required.")
    }
    list(index = I(i - 1L), elapsed = I(t - t[1]))
  })
}

.hm_temporal_call <- function(request) {
  .hm_require("processx")
  python <- getOption(
    "hypermodR.temporal_python",
    Sys.getenv("HYPERMODR_TEMPORAL_PYTHON")
  )
  if (!is.character(python) || length(python) != 1L || !file.exists(python)) {
    .hm_abort(
      "Set hypermodR.temporal_python to an isolated CPU PyTorch interpreter.",
      "hm_capability_error"
    )
  }
  worker <- .hm_resource("python", "hypermodr_worker", "temporal", "fit_cpu.py")
  wd <- tempfile("hm-time-")
  if (!dir.create(wd, mode = "0700")) {
    .hm_abort("Cannot create worker directory.")
  }
  on.exit(unlink(wd, recursive = TRUE))
  infile <- file.path(wd, "input.json")
  outfile <- file.path(wd, "output.json")
  jsonlite::write_json(
    request,
    infile,
    auto_unbox = TRUE,
    digits = NA,
    null = "null"
  )
  status <- processx::run(
    python,
    c("-I", "-B", worker, infile, outfile),
    wd = wd,
    timeout = 120000,
    error_on_status = FALSE
  )
  if (status$status != 0L || !file.exists(outfile)) {
    .hm_abort(
      paste0(
        "Temporal worker failed. Verify runtime, clock precision ",
        "and numeric bounds."
      ),
      "hm_backend_error"
    )
  }
  jsonlite::read_json(outfile, simplifyVector = FALSE)
}

.hm_fit_temporal <- function(model_id, x, y, task, parameters, control) {
  if (
    !model_id %in% .hm_temporal_ids() ||
      task$type != "temporal" ||
      !isTRUE(parameters$causal) ||
      !identical(parameters$pretrained, FALSE) ||
      !is.null(control$weights)
  ) {
    .hm_abort("Unsupported temporal specification.")
  }
  .hm_select(parameters, c("epochs", "rate", "causal", "pretrained"))
  groups <- .hm_temporal_input(x, control$observations)
  rate <- .hm_parameter(parameters, "rate", 0.001)
  epochs <- .hm_parameter(parameters, "epochs", 10L)
  if (
    !is.numeric(rate) ||
      length(rate) != 1L ||
      !is.finite(rate) ||
      rate <= 0 ||
      rate > 1 ||
      !is.numeric(epochs) ||
      length(epochs) != 1L ||
      !is.finite(epochs) ||
      epochs < 1 ||
      epochs > 1000 ||
      epochs != floor(epochs)
  ) {
    .hm_abort("Invalid temporal optimizer settings.")
  }
  family <- sub("^temporal_reference:", "", model_id)
  out <- .hm_temporal_call(list(
    operation = "fit",
    x = x,
    target = I(y),
    groups = groups,
    seed = as.integer(.hm_parameter(control, "seed", 1L)),
    family = family,
    rate = rate,
    epochs = as.integer(epochs)
  ))
  list(
    model_id = model_id,
    family = family,
    temporal_state = out$state,
    state_hash = .hm_hash(out$state),
    torch = out$torch,
    loss = out$loss,
    scientific_qualification = FALSE
  )
}

.hm_predict_temporal <- function(engine, x, obs) {
  if (!identical(.hm_hash(engine$temporal_state), engine$state_hash)) {
    .hm_abort("Changed temporal parameters.", "hm_integrity_error")
  }
  groups <- .hm_temporal_input(x, obs)
  out <- .hm_temporal_call(list(
    operation = "predict",
    x = x,
    groups = groups,
    seed = 1L,
    family = engine$family,
    state = engine$temporal_state,
    version = engine$torch
  ))
  unlist(out$values, use.names = FALSE)
}

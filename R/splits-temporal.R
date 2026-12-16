.hm_time_hash <- function(obs, time) {
  .hm_hash(list(
    observation_id = unname(as.character(obs$observation_id)),
    time = unname(as.double(obs[[time]]) + 0),
    intervals = lapply(
      obs[intersect(
        c(
          "feature_start",
          "feature_end",
          "label_end",
          "label_available_at",
          "prediction_at",
          "source_lineage_id",
          "sequence_id",
          "role"
        ),
        names(obs)
      )],
      function(z) if (is.numeric(z)) as.double(z) + 0 else unname(z)
    )
  ))
}
.hm_temporal_split <- function(
  obs,
  task,
  seed,
  time = "timestamp",
  cutoff = NULL,
  look_back = 0,
  embargo = 0
) {
  .hm_scalar_character(time, "time")
  if (!time %in% names(obs) ||
        !is.numeric(obs[[time]]) ||
        any(!is.finite(obs[[time]]))) {
    .hm_abort("Explicit finite numeric times required.")
  }
  if (is.null(cutoff) ||
        length(cutoff) !=
          1 || !is.finite(cutoff) ||
        length(look_back) !=
          1 || !is.finite(look_back) ||
        look_back < 0 || length(embargo) !=
        1 || !is.finite(embargo) ||
        embargo < 0) {
    .hm_abort("Explicit cutoff and nonnegative look-back/embargo required.")
  }
  component <- .hm_components(obs, .hm_split_groups(obs, task))
  train <- which(obs[[time]] < cutoff - embargo - look_back)
  for (field in intersect(
    c(
      "feature_start",
      "feature_end",
      "prediction_at",
      "label_end",
      "label_available_at"
    ),
    names(obs)
  )) {
    v <- obs[[field]]
    if (!is.numeric(v) || any(!is.finite(v))) {
      .hm_abort("Invalid temporal interval.")
    }
    if (field == "prediction_at" && any(v != obs[[time]])) {
      .hm_abort("Prediction time mismatch.")
    }
    if (field %in% c("feature_start", "feature_end") && any(v > obs[[time]])) {
      .hm_abort("Feature window includes future samples.", "hm_split_error")
    }
    if (field %in% c("label_end", "label_available_at")) {
      train <- train[v[train] < cutoff - embargo]
    }
  }
  if (
    any(obs$feature_start > obs$feature_end) ||
      any(obs$label_available_at < obs$label_end)
  ) {
    .hm_abort("Invalid temporal interval.")
  }
  test <- which(obs[[time]] >= cutoff)
  # Any group exposed in the future is excluded entirely from training.
  train <- train[!component[train] %in% component[test]]
  if (!length(train) ||
        !length(test)) {
    .hm_abort("No independent temporal train/test support.", "hm_split_error")
  }
  structure(
    list(
      design = "temporal", seed = seed, observation_id = obs$observation_id,
      train = train, test = test, excluded = setdiff(
        seq_len(nrow(obs)),
        c(train, test)
      ),
      component = component, time = time,
      time_hash = .hm_time_hash(obs, time),
      cutoff = cutoff, look_back = look_back,
      embargo = embargo,
      roles = obs[, intersect(
        c("role", "previous_outcome_access"),
        names(obs)
      ),
      drop = FALSE
      ]
    ),
    class = "hm_split"
  )
}

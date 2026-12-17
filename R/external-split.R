#' Protect a fixed external assessment cohort
#'
#' @inheritParams hm_split
#' @param external Logical vector with one element per observation, in row
#'   order. TRUE marks an external observation.
#' @param aliases Optional data frame with character columns `field`, `left`
#'   and `right`. Each row links two observed values of the same grouping
#'   column. Supply independently verified links only.
#' @param overlap Reject shared components (default) or `"exclude_training"`
#'   to remove all linked development observations from training.
#' @details Use globally scoped identifiers, recording known aliases before
#'   inspecting outcomes. Identity and overlapping source-window connections
#'   follow [hm_split()]. Links are transitive. Missing alias information
#'   cannot establish independence. No observations are moved into assessment.
#'   Pass the complete split to [hm_fit()] for a fixed workflow. Complete
#'   any tuning separately within retained development components. Use the
#'   component identifier as an additional grouping variable for that tuning.
#' @return An `hm_split` containing `train`, `test` and `excluded` row indices,
#'   `component` membership, the selector, links and an identity hash.
#' @examples
#' obs <- data.frame(observation_id = letters[1:4], subject_id = LETTERS[1:4])
#' task <- hm_task("y", "regression", "spectrum", "subject_id")
#' links <- data.frame(field = "subject_id", left = "B", right = "D")
#' fold <- hm_external_split(
#'   obs, task, obs$subject_id == "D", links, overlap = "exclude_training"
#' )
#' fold$excluded
#' @export
hm_external_split <- function(
  data, task, external, aliases = NULL,
  overlap = c("error", "exclude_training")
) {
  overlap <- match.arg(overlap)
  if (!inherits(task, "hm_task")) {
    .hm_abort("Expected task.")
  }
  obs <- .hm_observations(data)
  .hm_table(obs, "observation_id")
  if (!is.logical(external) || !is.null(dim(external)) ||
        length(external) != nrow(obs) || anyNA(external) ||
        !any(external) || all(external)) {
    .hm_abort("Select two cohorts by logical vector.", "hm_split_error")
  }
  external <- unname(external)
  groups <- .hm_split_groups(obs, task)
  component <- .hm_components(obs, groups, aliases)
  test <- which(external)
  linked <- component %in% component[test]
  excluded <- which(!external & linked)
  if (length(excluded) && overlap == "error") {
    .hm_abort("External and training identities overlap.", "hm_split_error")
  }
  train <- which(!linked)
  if (!length(train)) {
    .hm_abort("No independent training rows remain.", "hm_split_error")
  }
  windows <- c("source_id", "window_start", "window_end")
  fields <- unique(c("observation_id", groups, intersect(windows, names(obs))))
  ids <- lapply(fields, function(field) obs[[field]])
  structure(
    list(
      design = "external", train = train, test = test, excluded = excluded,
      component = component, observation_id = obs$observation_id,
      external = external, aliases = aliases, overlap = overlap,
      hash = .hm_hash(list(fields, ids, external, aliases, overlap))
    ),
    class = "hm_split"
  )
}

.hm_alias_edges <- function(aliases, obs, groups) {
  fields <- c("field", "left", "right")
  valid <- function(x) {
    is.character(x) && is.null(dim(x)) && !anyNA(x) && all(nzchar(trimws(x)))
  }
  if (!is.data.frame(aliases) || !identical(sort(names(aliases)), fields) ||
        !all(vapply(aliases, valid, logical(1))) ||
        !all(aliases$field %in% groups) || any(aliases$left == aliases$right)) {
    .hm_abort("Invalid grouping aliases.", "hm_split_error")
  }
  edges <- matrix(NA_integer_, nrow(aliases), 2L)
  for (field in unique(aliases$field)) {
    rows <- which(aliases$field == field)
    edges[rows, 1L] <- match(aliases$left[rows], obs[[field]])
    edges[rows, 2L] <- match(aliases$right[rows], obs[[field]])
  }
  if (anyNA(edges)) {
    .hm_abort("Aliases must link observed identifiers.", "hm_split_error")
  }
  edges
}

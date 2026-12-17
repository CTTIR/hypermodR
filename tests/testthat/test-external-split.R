test_that("a locked external cohort protects all linked training rows", {
  task <- hm_task("y", "regression", "spectrum", "subject_id")
  obs <- data.frame(
    observation_id = letters[1:8],
    subject_id = c("b", "b", "c", "d", "e", "f", "g", "h"),
    source_id = c("i", "j", "k", "k", "l", "m", "n", "o"),
    window_start = 1:8, window_end = 2:9, y = 1:8
  )
  external <- seq_len(8) > 6
  links <- data.frame(
    field = "subject_id", left = c("g", "b"), right = c("b", "c")
  )
  expect_error(
    hm_external_split(obs, task, external, links),
    class = "hm_split_error"
  )
  fold <- hm_external_split(obs, task, external, links, "exclude_training")
  expect_identical(fold$test, 7:8)
  expect_identical(fold$excluded, 1:4)
  expect_identical(fold$train, 5:6)
  expect_length(unique(fold$component[c(1:4, 7)]), 1)
  d <- hm_dataset(matrix(1:32, 8), obs, core_bands())
  wf <- hm_workflow(task, hm_recipe(), hm_model_spec("knn", task, list(k = 1)))
  expect_identical(hm_fit(wf, d, fold)$training, 5:6)
  stale <- fold
  stale$train <- 1:6
  expect_error(hm_fit(wf, d, stale), class = "hm_split_error")
  stale <- fold
  stale$aliases <- NULL
  expect_error(hm_fit(wf, d, stale), class = "hm_split_error")
  stale <- fold
  stale$inner <- list(list(train = 5L, test = 6L))
  expect_error(hm_fit(wf, d, stale), class = "hm_split_error")
  obs$subject_id[6] <- "changed"
  expect_error(
    hm_fit(wf, hm_dataset(matrix(1:32, 8), obs, core_bands()), fold),
    class = "hm_split_error"
  )
})

test_that("external selectors and alias edges must be explicit and valid", {
  task <- hm_task("y", "regression", "spectrum", "subject_id")
  obs <- data.frame(observation_id = letters[1:3], subject_id = letters[1:3])
  ext <- c(FALSE, FALSE, TRUE)
  expect_identical(hm_external_split(obs, task, ext)$train, 1:2)
  for (bad in list(1:3, TRUE, rep(TRUE, 3), !rep(TRUE, 3),
                   matrix(ext), c(TRUE, FALSE, NA))) {
    expect_error(hm_external_split(obs, task, bad), class = "hm_split_error")
  }
  links <- data.frame(field = "subject_id", left = "a", right = "b")
  for (bad in list(
    list(), links[1], transform(links, left = "z"),
    transform(links, field = "y"), transform(links, left = "b"),
    transform(links, left = NA_character_)
  )) {
    expect_error(
      hm_external_split(obs, task, ext, bad), class = "hm_split_error"
    )
  }
  obs$subject_id <- "same"
  expect_error(
    hm_external_split(obs, task, ext, overlap = "exclude_training"),
    class = "hm_split_error"
  )
})

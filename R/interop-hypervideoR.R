#' Import a checked spectral block or bind a lazy recording
#'
#' The materialized path requires no SDK. The lazy path opens the recording
#' locally for each bounded read using an installed hypervideoR and its reader.
#' Source integrity and reader compatibility are checked on open. Do not share
#' objects containing private resolver paths. Repeated slots must be reduced to
#' unique identities before import. Unknown support remains explicit in
#' `hm_read_block(x)$qc`. Existing spatial validity remains a separate field.
#' @param block A plain spectral block with values and logical valid arrays in
#'   row, column, band, slot order, spatial, quality and band_valid masks,
#'   frames and bands tables, geometry, quantity and provenance.
#' @param observations Optional observation table linked by frame_id.
#' @param x A hypervideoR block or immutable sequence descriptor.
#' @param profile Optional list of reader options for the lazy adapter.
#' @param resolver File path or list of paths for verified local reopening.
#' @param ... Reserved.
#' @return An HMSequence for bounded native reads.
#' @export
hm_from_hv_block <- function(block, observations = NULL) {
  d <- dim(block$values)
  f <- block$frames
  if (
    length(d) != 4L ||
      any(d < 1L) ||
      !is.numeric(block$values) ||
      !is.logical(block$valid) ||
      !identical(dim(block$valid), d) ||
      !is.logical(block$spatial) ||
      !identical(dim(block$spatial), d[c(1, 2, 4)]) ||
      !is.logical(block$band_valid) ||
      !identical(dim(block$band_valid), d[3:4]) ||
      !identical(dim(block$quality), d[c(1, 2, 4)]) ||
      !is.data.frame(f) ||
      nrow(f) != d[4]
  ) {
    .hm_abort("Inconsistent block dimensions.")
  }
  if (is.null(block$geometry$transform)) {
    .hm_abort("A regular spatial grid is required.")
  }
  g <- block$geometry
  if (!is.null(g$rows) && !is.null(g$cols)) {
    # The affine already maps local zero-based centres to the source grid.
    g$native_origin <- g$origin
    g$origin <- c(0, 0)
  }
  frames <- lapply(seq_len(d[4]), function(i) {
    array(block$values[, , , i], d[1:3])
  })
  masks <- lapply(seq_len(d[4]), function(i) {
    matrix(block$spatial[, , i], d[1], d[2])
  })
  p <- list(
    adapter = "hypervideoR",
    product = block$provenance,
    spatial_masks = masks,
    quantity = block$quantity,
    radiometric_unit = block$quantity$unit,
    hv_qc = unclass(block)[c("valid", "spatial", "quality", "band_valid")]
  )
  .hm_hv_build(frames, f, observations, block$bands, g, p)
}

.hm_hv_build <- function(frames, f, obs, bands, geometry, p) {
  if (
    !is.numeric(f$slot) ||
      any(!is.finite(f$slot) | f$slot < 1 | f$slot != floor(f$slot)) ||
      anyDuplicated(f$slot)
  ) {
    .hm_abort("Unique positive source slots required.")
  }
  .hm_scalar_character(p$product$source_sha256, "source_sha256")
  .hm_scalar_character(p$product$interpretation, "interpretation")
  if ("vendor_id" %in% names(f)) {
    names(f)[names(f) == "vendor_id"] <- "vendor_key"
  }
  f$source_timing <- f$timing_quality
  f$timing_quality <- NULL
  if (is.null(obs)) {
    obs <- data.frame(
      frame_id = f$frame_id,
      image_id = f$frame_id,
      observation_id = f$frame_id
    )
  }
  i <- match(obs$frame_id, f$frame_id)
  if (anyNA(i) || length(i) != nrow(obs)) {
    .hm_abort("Unknown observation frame.")
  }
  for (field in c("sequence_id", "acquisition_id", "source_sha256")) {
    actual <- if (field == "source_sha256") {
      rep(p$product$source_sha256, nrow(obs))
    } else {
      f[[field]][i]
    }
    if (field %in% names(obs) && !identical(obs[[field]], actual)) {
      .hm_abort("Conflicting {field}.")
    }
    obs[[field]] <- actual
  }
  if (anyNA(bands$wavelength)) {
    bands$availability <- ifelse(
      is.na(bands$wavelength),
      "unavailable",
      "declared"
    )
  }
  hm_portable_sequence(frames, f, obs, bands, geometry, p)
}

#' @rdname hm_from_hv_block
#' @export
hm_as_dataset.hv_block <- function(x, profile = NULL, ...) {
  hm_from_hv_block(x, ...)
}

#' @rdname hm_from_hv_block
#' @export
hm_as_dataset.hv_sequence <- function(
  x,
  profile = NULL,
  ...,
  resolver = NULL,
  observations = NULL
) {
  .hm_require("hypervideoR")
  .hm_reader_api("hypervideoR", "hv_validate")(x)
  if (
    !.hm_plain(resolver) ||
      (!identical(x$backend, "memory") && is.null(resolver))
  ) {
    .hm_abort("Supply a portable local resolver without live handles.")
  }
  .hm_select(
    if (is.null(profile)) list() else profile,
    c("space", "values", "policy")
  )
  if (!is.null(profile$space) && !identical(profile$space, "storage")) {
    .hm_abort("Lazy model reads require storage coordinates.")
  }
  sources <- lapply(x$frames$slot, function(i) {
    list(
      reader = "hv_block",
      dim = x$shape[1:3],
      slot = i,
      hash = x$interpretation
    )
  })
  p <- list(
    adapter = "hypervideoR",
    hv_source = x,
    hv_resolver = resolver,
    hv_profile = profile,
    quantity = x$quantity,
    product = list(
      source_sha256 = x$source_sha256,
      interpretation = x$interpretation
    ),
    radiometric_unit = if (identical(profile$values, "physical")) {
      x$quantity$unit
    } else {
      "native"
    }
  )
  .hm_hv_build(
    sources,
    x$frames,
    observations,
    x$bands,
    .hm_native_geometry(),
    p
  )
}

.hm_hv_open <- function(x) {
  .hm_require("hypervideoR")
  p <- x@provenance
  if (
    !all(vapply(
      x@sources,
      function(s) identical(s$hash, p$hv_source$interpretation),
      logical(1)
    )) ||
      !identical(x@frame_index$frame_id, p$hv_source$frames$frame_id) ||
      !identical(x@frame_index$slot, p$hv_source$frames$slot) ||
      !identical(x@frame_index$time, p$hv_source$frames$time)
  ) {
    .hm_abort("Changed recording identity.", "hm_source_error")
  }
  .hm_reader_api("hypervideoR", "hv_open")(p$hv_source, p$hv_resolver)
}

.hm_hv_read <- function(x, f, r, c, b, obs, budget) {
  h <- .hm_hv_open(x)
  on.exit(.hm_reader_api("hypervideoR", "hv_close")(h))
  z <- do.call(
    .hm_reader_api("hypervideoR", "hv_read_block"),
    c(
      list(
        h = h,
        slots = x@frame_index$slot[f],
        rows = r,
        cols = c,
        bands = b,
        budget_bytes = budget
      ),
      x@provenance$hv_profile
    )
  )
  piece <- hm_from_hv_block(z, obs)
  out <- hm_read_block(piece)
  out$frames <- x@frame_index[f, , drop = FALSE]
  out$band_map <- .hm_band_map(x, b)
  out$geometry$source_window <- list(rows = r, cols = c)
  out$geometry$source_dimensions <- x@provenance$hv_source$shape[1:2]
  out
}

# Optional readers may be installed at a revision predating the slot contract.
.hm_reader_api <- function(package, symbol) {
  if (!symbol %in% getNamespaceExports(package)) {
    .hm_abort(
      "Update {.pkg {package}} to a version exporting {.fn {symbol}}.",
      "hm_dependency_error"
    )
  }
  getExportedValue(package, symbol)
}

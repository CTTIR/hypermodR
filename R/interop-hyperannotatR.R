#' @rdname hm_as_dataset
#' @param observations Explicit acquisition and biological identities.
#' @export
hm_as_dataset.annot_image <- function(
  x, profile = NULL,
  observations = .hm_image_observations(), ...
) {
  .hm_require("hyperannotatR")
  d <- hyperannotatR::at_dims(x, 0L)
  b <- as.data.frame(hyperannotatR::at_bands(x))
  if (any(
    !is.na(b$wavelength) &
      !b$unit %in% "nm"
  )) {
    .hm_abort(
      "Only source-declared nm wavelengths are admitted.",
      "hm_unsupported_error"
    )
  }
  b$availability <- ifelse(
    is.na(b$wavelength),
    "unavailable", "declared"
  )
  b$unit <- "nm"
  b$native_index <- b$index
  rows <- .hm_indices(profile$rows, d[2], "rows")
  cols <- .hm_indices(profile$cols, d[1], "cols")
  if (any(diff(rows) != 1L) || any(diff(cols) != 1L)) {
    .hm_abort("Contiguous tiles required.")
  }
  keep <- .hm_indices(profile$bands, nrow(b), "bands")
  b <- b[keep, , drop = FALSE]
  geo <- .hm_native_geometry()
  geo$origin <- c(cols[1] - 1, rows[1] - 1)
  bytes <- prod(as.double(c(length(rows), length(cols), nrow(b)))) *
    8
  if (bytes > getOption("hypermodR.block_bytes", 256 * 1024^2)) {
    .hm_abort(
      "Annotation materialisation exceeds block budget.",
      "hm_resource_error"
    )
  }
  v <- hyperannotatR::at_tile(
    x,
    xrange = range(cols),
    yrange = range(rows),
    bands = keep,
    level = 0L
  )
  hm_dataset(
    v, observations, b, geo, list(
      adapter = "hyperannotatR",
      manifest = hyperannotatR::at_interop_manifest(x, hash_sources = TRUE),
      hsi_meta = hyperannotatR::at_hsi_meta(x),
      materialisation = "bounded public tile"
    )
  )
}
#' @rdname hm_as_dataset
#' @export
hm_as_dataset.annot_project <- function(x, profile = NULL, ...) {
  out <- hm_as_dataset(x$image, profile, ...)
  out@provenance$annotation_manifest <- hyperannotatR::at_interop_manifest(
    x,
    hash_sources = TRUE
  )
  out@provenance$annotation_revision <- hyperannotatR::at_annotation_revision(x)
  methods::validObject(out)
  out
}

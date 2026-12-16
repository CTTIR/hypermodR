#' @rdname hm_as_dataset
#' @export
hm_as_dataset.cuvis_session <- function(x, profile = NULL, ...) {
  .hm_require("cuvis.r")
  if (length(x$path) == 1L && file.exists(x$path)) {
    .hm_require("hypervideoR")
    src <- .hm_reader_api("hypervideoR", "hv_source")(x$path)
    return(hm_as_dataset(src, profile, resolver = x$path, ...))
  }
  .hm_abort(
    paste0(
      "CUVIS session enumeration is unqualified: public ",
      "item-type counts and source-backed timing/scaling ",
      "evidence are required. Use explicitly indexed portable ",
      "exports."
    ),
    "hm_unsupported_error"
  )
}
#' @rdname hm_as_dataset
#' @export
hm_as_dataset.cuvis_measurement <- function(x, profile = NULL, ...) {
  .hm_require("cuvis.r")
  if (
    length(x$session_path) == 1L &&
      file.exists(x$session_path) &&
      is.list(profile) &&
      all(c("rows", "cols", "bands") %in% names(profile))
  ) {
    .hm_select(profile, c("rows", "cols", "bands"))
    session <- .hm_reader_api("cuvis.r", "cuvis_session")(x$session_path)
    info <- .hm_reader_api("cuvis.r", "cuvis_session_info")(session)
    if (
      !identical(x$item_type, "all_frames") &&
        !(identical(x$item_type, "no_gaps") &&
            isTRUE(info$slots == info$frames))
    ) {
      .hm_abort(
        "Select an explicit physical science slot.",
        "hm_unsupported_error"
      )
    }
    sel <- lapply(profile, function(v) {
      if (is.null(v)) {
        .hm_abort("Explicit bounded selections required.")
      }
      .hm_indices(v, .Machine$integer.max, "selection")
    })
    if (any(diff(sel$rows) != 1L) || any(diff(sel$cols) != 1L)) {
      .hm_abort("Contiguous grid required.")
    }
    if (
      prod(as.double(lengths(sel))) * 32 >
        getOption("hypermodR.block_bytes", 256 * 1024^2)
    ) {
      .hm_abort("Selection exceeds block budget.", "hm_resource_error")
    }
    z <- do.call(
      .hm_reader_api("cuvis.r", "cuvis_read_slot"),
      c(list(session = session, slot = x$index), sel)
    )
    if (
      z$status != "ok" ||
        !identical(
          z$values,
          do.call(.hm_reader_api("cuvis.r", "cuvis_get_cube"), c(list(x), sel))
        )
    ) {
      .hm_abort(
        "Current measurement does not match stored samples.",
        "hm_source_error"
      )
    }
    key <- digest::digest(file = x$session_path, algo = "sha256")
    id <- paste(key, "cube", x$index, sep = "/")
    geo <- .hm_native_geometry()
    geo$origin <- c(sel$cols[1] - 1, sel$rows[1] - 1)
    obs <- .hm_image_observations(id)
    obs$source_sha256 <- key
    obs$sequence_id <- paste(key, "cube", sep = "/")
    bands <- data.frame(
      wavelength = as.numeric(z$wavelengths),
      native_index = sel$bands
    )
    return(hm_dataset(
      z$values,
      obs,
      bands,
      geo,
      list(
        adapter = "cuvis.r",
        slot = x$index,
        source_sha256 = key,
        radiometric_unit = "native",
        sdk = z$provenance,
        capture_time_ms = z$after$capture_time,
        frame_flags = z$frame_flags,
        quality = z$quality,
        spatial_masks = list(if (is.null(z$quality)) NULL else z$quality == 0)
      )
    ))
  }
  .hm_abort(
    paste0(
      "CUVIS SDK scaling is unqualified. Export an explicitly ",
      "declared numeric cube; processing mode alone cannot ",
      "establish scaling."
    ),
    "hm_unsupported_error"
  )
}

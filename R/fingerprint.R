#' Return the fingerprint specification
#'
#' @return A named list describing the fingerprint primitive.
#' @noRd
pair_fingerprint_spec <- function() {
  list(
    version = pair_contract_version("fingerprint"),
    canonicalization_version = pair_contract_version("canonicalization"),
    algorithm = pair_contract_version("fingerprint_algorithm"),
    prefixes = c(
      data = "PAIR-data",
      context = "PAIR-context",
      design = "PAIR-design",
      analysis = "PAIR-analysis"
    )
  )
}

#' Hash raw bytes using PAIR's fingerprint primitive
#'
#' @param payload A raw vector.
#'
#' @return A lowercase hexadecimal SHA-256 string.
#' @noRd
pair_sha256 <- function(payload) {
  if (!is.raw(payload)) {
    stop("`payload` must be a raw vector.", call. = FALSE)
  }

  digest::digest(
    payload,
    algo = pair_contract_version("fingerprint_algorithm"),
    serialize = FALSE
  )
}

pair_int32_bytes <- function(x) {
  con <- rawConnection(raw(), open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(as.integer(x), con, size = 4L, endian = "big")
  rawConnectionValue(con)
}

pair_double_bytes <- function(x) {
  con <- rawConnection(raw(), open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(as.double(x), con, size = 8L, endian = "big")
  rawConnectionValue(con)
}

pair_utf8_bytes <- function(x) {
  charToRaw(enc2utf8(x))
}

pair_frame_bytes <- function(tag, parts = list()) {
  tag_raw <- pair_utf8_bytes(tag)
  out <- c(pair_int32_bytes(length(tag_raw)), tag_raw, pair_int32_bytes(length(parts)))
  for (part in parts) {
    if (!is.raw(part)) {
      stop("Fingerprint frame parts must be raw vectors.", call. = FALSE)
    }
    out <- c(out, pair_int32_bytes(length(part)), part)
  }
  out
}

pair_utf8_hex <- function(x) {
  vapply(
    enc2utf8(x),
    function(value) paste(sprintf("%02x", as.integer(charToRaw(value))), collapse = ""),
    character(1),
    USE.NAMES = FALSE
  )
}

pair_order_utf8 <- function(x) {
  order(pair_utf8_hex(x), method = "radix", na.last = TRUE)
}

pair_encode_atomic_element <- function(x, i) {
  if (is.na(x[[i]])) {
    return(pair_frame_bytes("na"))
  }
  if (is.character(x)) {
    return(pair_frame_bytes("character", list(pair_utf8_bytes(x[[i]]))))
  }
  if (is.logical(x)) {
    return(pair_frame_bytes("logical", list(as.raw(as.integer(x[[i]])))))
  }
  if (is.integer(x)) {
    return(pair_frame_bytes("integer", list(pair_int32_bytes(x[[i]]))))
  }
  if (is.double(x)) {
    value <- x[[i]]
    if (identical(value, -0)) {
      value <- 0
    }
    return(pair_frame_bytes("double", list(pair_double_bytes(value))))
  }
  if (is.raw(x)) {
    return(pair_frame_bytes("raw", list(x[[i]])))
  }
  pair_contract_error("Unsupported atomic type in canonical fingerprint payload.")
}

pair_encode_atomic <- function(x) {
  parts <- lapply(seq_along(x), function(i) pair_encode_atomic_element(x, i))
  pair_frame_bytes(typeof(x), parts)
}

pair_posix_timezone <- function(x) {
  tz <- attr(x, "tzone")
  if (is.null(tz) || !length(tz) || is.na(tz[[1L]])) "" else as.character(tz[[1L]])
}

pair_encode_posixct <- function(x) {
  tz <- pair_posix_timezone(x)
  values <- lapply(seq_along(x), function(i) {
    if (is.na(x[[i]])) {
      pair_frame_bytes("na")
    } else {
      microseconds <- round(as.double(x[[i]]) * 1e6)
      pair_frame_bytes(
        "utc_microseconds",
        list(pair_utf8_bytes(format(microseconds, scientific = FALSE, trim = TRUE)))
      )
    }
  })
  pair_frame_bytes("datetime", c(list(pair_utf8_bytes(tz)), values))
}

pair_encode_factor <- function(x) {
  pair_frame_bytes(
    if (is.ordered(x)) "ordered_factor" else "factor",
    list(
      pair_encode_atomic(enc2utf8(levels(x))),
      pair_encode_atomic(as.character(x))
    )
  )
}

pair_encode_names <- function(names_value) {
  if (is.null(names_value)) {
    return(pair_frame_bytes("unnamed"))
  }
  pair_encode_atomic(enc2utf8(names_value))
}

pair_canonical_bytes <- function(x) {
  if (is.null(x)) {
    return(pair_frame_bytes("null"))
  }
  if (inherits(x, "POSIXt")) {
    return(pair_encode_posixct(as.POSIXct(x)))
  }
  if (inherits(x, "Date")) {
    return(pair_frame_bytes("date", list(pair_encode_atomic(as.double(x)))))
  }
  if (is.factor(x)) {
    return(pair_encode_factor(x))
  }
  if (is.data.frame(x)) {
    nms <- names(x)
    if (is.null(nms) || anyNA(nms) || any(!nzchar(nms)) || anyDuplicated(nms)) {
      pair_contract_error("Data-frame fingerprint fields require unique non-empty names.")
    }
    idx <- pair_order_utf8(nms)
    columns <- lapply(idx, function(i) {
      pair_frame_bytes(
        "column",
        list(pair_utf8_bytes(nms[[i]]), pair_canonical_bytes(x[[i]]))
      )
    })
    return(pair_frame_bytes("data_frame", c(list(pair_int32_bytes(nrow(x))), columns)))
  }
  if (is.list(x)) {
    nms <- names(x)
    if (!is.null(nms)) {
      if (anyNA(nms) || any(!nzchar(nms)) || anyDuplicated(nms)) {
        pair_contract_error("Named fingerprint lists require unique non-empty names.")
      }
      idx <- pair_order_utf8(nms)
      parts <- lapply(idx, function(i) {
        pair_frame_bytes("field", list(pair_utf8_bytes(nms[[i]]), pair_canonical_bytes(x[[i]])))
      })
      return(pair_frame_bytes("named_list", parts))
    }
    return(pair_frame_bytes("list", lapply(x, pair_canonical_bytes)))
  }
  if (is.atomic(x)) {
    return(pair_frame_bytes(
      "atomic",
      list(pair_encode_names(names(x)), pair_encode_atomic(x))
    ))
  }
  pair_contract_error("Object type cannot be represented in a canonical fingerprint payload.")
}

pair_fingerprint_object <- function(prefix, object) {
  pair_assert_scalar_character(prefix, "prefix")
  payload <- pair_frame_bytes(
    "PAIR-fingerprint",
    list(
      pair_utf8_bytes(prefix),
      pair_canonical_bytes(pair_contract_version("fingerprint")),
      pair_canonical_bytes(pair_contract_version("canonicalization")),
      pair_canonical_bytes(object)
    )
  )
  pair_sha256(payload)
}

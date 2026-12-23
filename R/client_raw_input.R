# Fetching owns the original response file; parsing always runs after cache reuse.
.raw_ensure_parent_dir <- function(path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
}

.raw_http_download <- function(url, query, path, max_attempts = 3L, initial_sleep = 1) {
  .raw_ensure_parent_dir(path)
  for (attempt in seq_len(max_attempts)) {
    result <- tryCatch(
      {
        response <- httr::GET(url,
          query = query, httr::write_disk(path, overwrite = TRUE),
          httr::timeout(120)
        )
        httr::stop_for_status(response)
        invisible(path)
      },
      error = identity
    )
    if (!inherits(result, "error")) {
      return(invisible(path))
    }
    if (attempt == max_attempts) stop(result)
    Sys.sleep(initial_sleep * 2^(attempt - 1L))
  }
}

# Calendar-aligned [start, end] date pairs covering date_from to date_to. Pieces that would
# start after today merge into the piece holding today, so future periods share one request.
.raw_date_chunks <- function(date_from, date_to, chunk_by) {
  date_from <- as.Date(date_from)
  date_to <- as.Date(date_to)
  starts <- unique(c(date_from, seq(lubridate::floor_date(date_from, chunk_by), date_to,
    by = chunk_by
  )))
  starts <- starts[starts >= date_from & starts <= max(date_from, Sys.Date())]
  ends <- c(starts[-1] - 1, date_to)
  Map(function(start, end) list(start, end), starts, ends)
}

# Joins CSV responses into one file, keeping the first header and each piece's rows unchanged.
.raw_concat_csv <- function(pieces, path) {
  .raw_ensure_parent_dir(path)
  out <- file(path, "wb")
  on.exit(close(out), add = TRUE)
  header <- NULL
  newline <- as.raw(10L)
  for (piece in pieces) {
    size <- file.info(piece)$size
    if (is.na(size) || size == 0) next
    bytes <- readBin(piece, "raw", n = size)
    header_end <- match(newline, bytes)
    if (is.na(header_end)) header_end <- length(bytes) + 1L
    piece_header <- sub("\r$", "", rawToChar(bytes[seq_len(header_end - 1L)]))
    body <- bytes[-seq_len(min(header_end, length(bytes)))]
    if (is.null(header)) {
      header <- piece_header
      writeBin(c(charToRaw(header), newline), out)
    } else if (!identical(piece_header, header)) {
      stop("CSV pieces have different headers: ", header, " vs ", piece_header, call. = FALSE)
    }
    if (length(body) > 0) {
      writeBin(body, out)
      if (body[[length(body)]] != newline) writeBin(newline, out)
    }
  }
  invisible(path)
}

# Fills one cache file (such as a year) from chunk_by pieces joined together, because a large query
# the API has not cached yet can outlast the request timeout. A closed range is tried whole first,
# since the API usually has it cached; a range that reaches today is new, so it goes straight to
# pieces. Each piece gets the usual retries.
.raw_http_download_chunked <- function(url, query, path, chunk_by, max_attempts = 3L,
                                       initial_sleep = 1) {
  date_from <- as.Date(query$date_from)
  date_to <- as.Date(query$date_to)
  if (date_to < Sys.Date()) {
    log_debug(paste0("Fetching ", basename(url), " for ", date_from, " to ", date_to))
    whole <- tryCatch(
      .raw_http_download(url, query, path, max_attempts = 1L, initial_sleep = initial_sleep),
      error = identity
    )
    if (!inherits(whole, "error")) {
      return(invisible(path))
    }
    log_warn(paste0(
      "Request to ", basename(url), " for ", date_from, " to ", date_to, " failed (",
      conditionMessage(whole), "); fetching it by ", chunk_by
    ))
  }
  pieces <- .raw_date_chunks(date_from, date_to, chunk_by)
  piece_paths <- vapply(pieces, function(piece) tempfile(fileext = ".csv"), character(1))
  on.exit(unlink(piece_paths), add = TRUE)
  for (i in seq_along(pieces)) {
    piece_query <- query
    piece_query$date_from <- as.character(pieces[[i]][[1]])
    piece_query$date_to <- as.character(pieces[[i]][[2]])
    log_debug(paste0(
      "Fetching ", basename(url), " for ", piece_query$date_from, " to ", piece_query$date_to
    ))
    .raw_http_download(url, piece_query, piece_paths[[i]], max_attempts, initial_sleep)
  }
  .raw_concat_csv(piece_paths, path)
}

.raw_input_get <- function(name, key, extension, populate_fun, decode_fun, stage,
                           use_cache = TRUE, validate_fun = decode_fun) {
  path <- file.path(
    creaco2tracker_cache_dir(), "raw",
    paste0(name, "_", digest::digest(key), ".", extension)
  )
  cache_file_get_or_refresh(
    filepath = path,
    populate_fun = populate_fun,
    validate_fun = function(path) {
      .pipeline_input_file(path, stage, paste0(name, "_000_raw.", extension))
      validate_fun(path)
      invisible(path)
    },
    consume_fun = function(path) {
      .pipeline_input_file(path, stage, paste0(name, "_000_raw.", extension))
      .pipeline_snapshot(decode_fun(path), stage, paste0(name, "_010_decoded"))
    },
    use_cache = use_cache
  )
}

.raw_read_csv <- function(path) {
  if (file.info(path)$size == 0) {
    return(tibble::tibble())
  }
  readr::read_csv(path, col_types = readr::cols(), show_col_types = FALSE)
}

# CREA CSV endpoints share splitting and decoding, without creahelpers' processed cache.
# split_by sets the requests' date ranges and cache files. chunk_by (such as "week") downloads
# each range in smaller requests joined into that range's cache file; see
# .raw_http_download_chunked for when it applies.
.crea_raw_get <- function(endpoint, date_from = NULL, date_to = NULL, split_by = NULL,
                          ..., params = list(), use_cache = TRUE, stage, chunk_by = NULL,
                          max_retries = 3L, initial_sleep = 1, verbose = FALSE) {
  if (!grepl("^https?://", endpoint)) endpoint <- paste0("https://", endpoint)
  params <- utils::modifyList(
    list(date_from = date_from, date_to = date_to, format = "csv"),
    utils::modifyList(params, list(...))
  )
  implicit_date_to <- is.null(params$date_to)
  if (implicit_date_to) params$date_to <- Sys.Date()
  intervals <- list(list(params$date_from, params$date_to))
  if (!is.null(params$date_from) && !is.null(split_by)) {
    dates <- seq(as.Date(params$date_from), as.Date(params$date_to), by = split_by)
    ends <- c(dates[-1], as.Date(params$date_to) + 1) - 1
    intervals <- Map(function(start, end) list(start, end), dates, ends)
  }
  dplyr::bind_rows(lapply(intervals, function(interval) {
    query <- params
    query$date_from <- interval[[1]]
    query$date_to <- interval[[2]]
    query <- lapply(query, function(x) paste(as.character(x), collapse = ","))
    safe <- query[!names(query) %in% c("api_key", "token", "key")]
    # Timeless endpoints (such as IEA conversion factors) keep a stable cache key.
    if (implicit_date_to && is.null(params$date_from)) safe$date_to <- NULL
    name <- paste0(basename(endpoint), "_", .pipeline_variant(safe))
    .raw_input_get(
      name, list(endpoint, safe), "csv",
      function(path) {
        if (is.null(chunk_by) || is.null(params$date_from)) {
          return(.raw_http_download(endpoint, query, path, max_retries, initial_sleep))
        }
        .raw_http_download_chunked(endpoint, query, path, chunk_by, max_retries, initial_sleep)
      },
      .raw_read_csv, stage, use_cache
    )
  }))
}

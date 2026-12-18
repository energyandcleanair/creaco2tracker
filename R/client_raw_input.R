# Fetching owns the original response file; parsing always runs after cache reuse.
.raw_http_download <- function(url, query, path, max_attempts = 3L, initial_sleep = 1) {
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

# Chunked downloads fill one cache file (such as a year) from smaller requests, because a
# large query the API has not cached yet can outlast the request timeout:
#
#   .raw_http_download_chunked()   one range, such as a year
#   -> .raw_download_range()       try it whole; if that fails, split it into chunk_by pieces
#      -> .raw_download_piece()    reuse the piece's cache file, or fetch it:
#         -> .raw_download_range() try it whole; if that fails, split it in two, and so on
#   <- .raw_concat_csv()           join the parts into the parent's file
#
# Only a single day gets every retry, so a slow API costs one timeout per split. A range that
# reaches today skips the whole request, since its query is new; a closed range tries it first,
# because the API usually has it cached already.
.raw_http_download_chunked <- function(url, query, path, chunk_by, max_attempts = 3L,
                                       initial_sleep = 1, use_cache = TRUE) {
  .raw_download_range(url, query, path, max_attempts, initial_sleep, use_cache,
    split = function(date_from, date_to) .raw_date_chunks(date_from, date_to, chunk_by),
    try_whole = as.Date(query$date_to) < Sys.Date()
  )
}

# Requests a range once (with every retry if it is a single day). If that fails or is skipped,
# fetches each part from split() as a piece and joins them into path.
.raw_download_range <- function(url, query, path, max_attempts, initial_sleep, use_cache,
                                split = .raw_halves, try_whole = TRUE) {
  date_from <- as.Date(query$date_from)
  date_to <- as.Date(query$date_to)
  if (date_from >= date_to) {
    log_debug(paste0("Fetching ", basename(url), " for ", date_from))
    return(.raw_http_download(url, query, path, max_attempts, initial_sleep))
  }
  if (try_whole) {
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
      conditionMessage(whole), "); splitting it"
    ))
  }
  parts <- split(date_from, date_to)
  part_paths <- vapply(parts, function(part) tempfile(fileext = ".csv"), character(1))
  on.exit(unlink(part_paths), add = TRUE)
  cached <- character()
  for (i in seq_along(parts)) {
    cached <- c(cached, .raw_download_piece(
      url, .raw_with_dates(query, parts[[i]][[1]], parts[[i]][[2]]),
      part_paths[[i]], max_attempts, initial_sleep, use_cache
    ))
  }
  tryCatch(.raw_concat_csv(part_paths, path), error = function(e) {
    # One of the pieces holds something other than the expected CSV, such as an error page.
    # Drop the range's cached pieces so the next run fetches them again.
    unlink(cached)
    stop(e)
  })
}

# Sources such as ENTSOG still fill in and revise the last few days, so newer pieces are not cached.
RAW_PIECE_SETTLE_DAYS <- 7L

# Fetches one piece into path. A piece that ended more than RAW_PIECE_SETTLE_DAYS ago is kept in
# its own cache file, so a failed or repeated run resumes from the pieces it already has. Returns
# that cache file's path, or nothing when the piece is not cached.
.raw_download_piece <- function(url, query, path, max_attempts, initial_sleep, use_cache) {
  fetch <- function(piece_path) {
    .raw_download_range(url, query, piece_path, max_attempts, initial_sleep, use_cache)
  }
  if (!use_cache || as.Date(query$date_to) >= Sys.Date() - RAW_PIECE_SETTLE_DAYS) {
    fetch(path)
    return(character())
  }
  safe <- query[!names(query) %in% c("api_key", "token", "key")]
  cache_path <- file.path(
    creaco2tracker_cache_dir(), "raw", "pieces",
    paste0(
      basename(url), "_", .pipeline_variant(safe), "_", digest::digest(list(url, safe)), ".csv"
    )
  )
  cache_file_get_or_refresh(
    filepath = cache_path,
    populate_fun = fetch,
    consume_fun = function(piece_path) file.copy(piece_path, path, overwrite = TRUE),
    validate_fun = function(piece_path) {
      # A finished period with no rows is an API glitch; caching it would hide the gap for good.
      if (nrow(.raw_read_csv(piece_path)) == 0) {
        stop("No rows for ", basename(url), " from ", query$date_from, " to ", query$date_to,
          call. = FALSE
        )
      }
    }
  )
  cache_path
}

.raw_halves <- function(date_from, date_to) {
  middle <- date_from + floor(as.numeric(date_to - date_from) / 2)
  list(list(date_from, middle), list(middle + 1, date_to))
}

.raw_with_dates <- function(query, date_from, date_to) {
  query$date_from <- as.character(date_from)
  query$date_to <- as.character(date_to)
  query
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
        .raw_http_download_chunked(
          endpoint, query, path, chunk_by, max_retries, initial_sleep, use_cache
        )
      },
      .raw_read_csv, stage, use_cache
    )
  }))
}

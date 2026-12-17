read_random_dates <- function(path) {
  if (!file.exists(path)) {
    stop("Random dates file not found: ", path)
  }

  rand_dates <- read.table(
    path,
    header = TRUE,
    sep = "\t",
    stringsAsFactors = FALSE,
    check.names = FALSE,
    quote = "\"",
    comment.char = ""
  )

  if (!"Date" %in% names(rand_dates)) {
    stop("Random dates file is missing required column 'Date': ", path)
  }

  date_text <- trimws(as.character(rand_dates$Date))
  if (any(!nzchar(date_text))) {
    stop("Random dates file contains missing dates.")
  }

  month_numbers <- setNames(
    sprintf("%02d", 1:12),
    c("jan", "feb", "mar", "apr", "may", "jun",
      "jul", "aug", "sep", "oct", "nov", "dec")
  )

  parsed_dates <- rep(as.Date(NA), length(date_text))

  iso <- grepl("^\\d{4}-\\d{2}-\\d{2}$", date_text)
  if (any(iso)) {
    iso_indices <- which(iso)
    iso_dates <- suppressWarnings(as.Date(date_text[iso], format = "%Y-%m-%d"))
    valid_iso <- !is.na(iso_dates) &
      format(iso_dates, "%Y-%m-%d") == date_text[iso]
    parsed_dates[iso_indices[valid_iso]] <- iso_dates[valid_iso]
  }

  legacy <- grepl(
    "^\\d{1,2}-[A-Za-z]{3}-\\d{2}(?:\\d{2})?$",
    date_text,
    perl = TRUE
  )
  if (any(legacy)) {
    legacy_parts <- regexec(
      "^([0-9]{1,2})-([A-Za-z]{3})-([0-9]{2}(?:[0-9]{2})?)$",
      date_text[legacy],
      perl = TRUE
    )
    legacy_matches <- regmatches(date_text[legacy], legacy_parts)

    for (i in seq_along(legacy_matches)) {
      parts <- legacy_matches[[i]]
      if (length(parts) != 4L) {
        next
      }

      day <- parts[[2]]
      month <- tolower(parts[[3]])
      year_text <- parts[[4]]
      year <- suppressWarnings(as.integer(year_text))
      if (nchar(year_text) == 2L) {
        year <- if (year <= 69L) 2000L + year else 1900L + year
      }
      if (!month %in% names(month_numbers) || is.na(year)) {
        next
      }

      iso_text <- sprintf("%04d-%s-%02d", year, month_numbers[[month]],
                          suppressWarnings(as.integer(day)))
      candidate <- suppressWarnings(as.Date(iso_text, format = "%Y-%m-%d"))
      if (!is.na(candidate) &&
          format(candidate, "%Y-%m-%d") == iso_text) {
        parsed_dates[which(legacy)[i]] <- candidate
      }
    }
  }

  invalid <- is.na(parsed_dates)
  if (any(invalid)) {
    stop(
      "Random dates file contains invalid dates (use YYYY-MM-DD): ",
      paste(unique(date_text[invalid]), collapse = ", ")
    )
  }

  if (anyDuplicated(as.character(parsed_dates))) {
    stop("Random dates file contains duplicate dates.")
  }

  rand_dates$Date <- parsed_dates
  rand_dates
}

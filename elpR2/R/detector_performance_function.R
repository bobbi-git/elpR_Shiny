##### Input validation #####
validate_inputs <- function(truth_tables, det_tables, schedule_path, score_column = "Score") {
  if(length(truth_tables) == 0) stop("No truth tables found")
  if(length(det_tables) == 0) stop("No detector tables found")
  if(!file.exists(schedule_path)) stop("Schedule file not found: ", schedule_path)

  for(i in seq_along(det_tables)) {
    if(!score_column %in% names(det_tables[[i]])) {
      warning("No ", score_column, " column in detector table ", i,
              ". Using default score of 1.0")
    }
  }
  return(TRUE)
}

#' Evaluate detector performance
#'
#' Reads Raven-style truth and detector selection-table folders and evaluates
#' detections against a schedule file. If `Begin File` is absent, filenames are
#' derived from `Begin Path`.
#'
#' @param truth_folder Folder containing truth selection tables.
#' @param detector_folder Folder containing detector selection tables.
#' @param schedule_path Path to the schedule .txt file.
#' @param output_dir Optional folder for evaluator outputs and the schedule-filter report.
#' @param score_column Name of the detector score column.
#' @param min_threshold Lowest score threshold to evaluate.
#' @param thresh_bin Score threshold increment.
#' @param min_overlap_percent Minimum overlap percentage for a match.
#' @param class_column Optional truth/detector class column name.
#' @param class_specific Whether to evaluate classes separately.
#' @param save_tables Which annotated tables to save.
#'
#' @returns A list containing overall metrics, plots, and optional class results.
#'
#' @export
detector_performance_function <- function(truth_folder,
                                          detector_folder,
                                          schedule_path,
                                          output_dir = NULL,
                                          score_column = "Confidence",
                                          min_threshold = 0.1,
                                          thresh_bin = 0.05,
                                          min_overlap_percent = 0,
                                          class_column = NULL,
                                          class_specific = FALSE,
                                          save_tables = "min_threshold_only") {
  if (!dir.exists(truth_folder)) {
    stop("Truth table folder does not exist: ", truth_folder)
  }
  if (!dir.exists(detector_folder)) {
    stop("Detector table folder does not exist: ", detector_folder)
  }
  if (!file.exists(schedule_path)) {
    stop("Schedule file does not exist: ", schedule_path)
  }

  read_tables <- function(folder) {
    paths <- list.files(
      path = folder,
      recursive = TRUE,
      full.names = TRUE,
      pattern = "\\.txt$",
      ignore.case = TRUE
    )
    if (length(paths) == 0) {
      stop("No .txt selection tables found in folder: ", folder)
    }
    tables <- lapply(paths, function(path) {
      tryCatch(
        utils::read.table(
          file = path,
          header = TRUE,
          sep = "\t",
          check.names = FALSE,
          quote = "\"",
          comment.char = ""
        ),
        error = function(error) {
          stop("Could not read selection table ", basename(path),
               ": ", conditionMessage(error),
               call. = FALSE)
        }
      )
    })
    names(tables) <- basename(paths)
    lapply(tables, function(df) {
      character_columns <- names(df)[vapply(df, is.character, logical(1))]
      if (length(character_columns) > 0) {
        df[character_columns] <- lapply(df[character_columns], trimws)
      }
      if (!"Begin File" %in% names(df) && "Begin Path" %in% names(df)) {
        df[["Begin File"]] <- basename(as.character(df[["Begin Path"]]))
      }
      df
    })
  }

  truth_tables <- read_tables(truth_folder)
  det_tables <- read_tables(detector_folder)
  check_required_columns(truth_tables, "truth")
  check_required_columns(det_tables, "detector")
  validate_inputs(truth_tables, det_tables, schedule_path, score_column)

  thresholds <- seq(
    from = min_threshold,
    to = 0.999,
    by = thresh_bin
  )

  evaluate_detections(
    truth_tables = truth_tables,
    det_tables = det_tables,
    schedule_path = schedule_path,
    score_thresholds = thresholds,
    min_overlap_percent = min_overlap_percent,
    output_dir = output_dir,
    class_column = class_column,
    class_specific = class_specific,
    score_column = score_column,
    save_tables = save_tables
  )
}

##### check required columns in tables #####
check_required_columns <- function(table_list, list_name = "") {
  required_cols <- c("File Offset (s)", "Begin Time (s)", "End Time (s)")

  for(i in seq_along(table_list)) {
    df <- table_list[[i]]

    message("\nChecking table ", i, " in ", list_name, " list:")
    message("Found columns: ", paste(names(df), collapse = ", "))

    missing_cols <- required_cols[!required_cols %in% names(df)]
    file_column <- if ("Begin File" %in% names(df)) {
      "Begin File"
    } else if ("Begin Path" %in% names(df)) {
      "Begin Path"
    } else {
      NULL
    }
    if (is.null(file_column)) {
      missing_cols <- c("Begin File or Begin Path", missing_cols)
    }

    if(length(missing_cols) > 0) {
      message("WARNING: Missing required columns: ", paste(missing_cols, collapse = ", "))
    } else {
      message("SUCCESS: All required columns present")
    }

    if(length(missing_cols) == 0) {
      na_counts <- sapply(df[c(required_cols, file_column)], function(x) sum(is.na(x)))
      if(any(na_counts > 0)) {
        message("WARNING: Found NA values in required columns:")
        for(col in names(na_counts)) {
          if(na_counts[col] > 0) {
            message("  ", col, ": ", na_counts[col], " NA values")
          }
        }
      } else {
        message("SUCCESS: No NA values in required columns")
      }
    }
  }
}


##### standardize the tables #####
standardize_table <- function(df, is_detector = TRUE, class_column = NULL, score_column = "Score", table_source = "unknown") {
  required_cols <- c("File Offset (s)", "Begin Time (s)", "End Time (s)")

  missing_cols <- required_cols[!required_cols %in% names(df)]
  file_name_column <- if ("Begin File" %in% names(df)) {
    "Begin File"
  } else if ("Begin Path" %in% names(df)) {
    "Begin Path"
  } else {
    NULL
  }
  if (is.null(file_name_column)) {
    missing_cols <- c("Begin File or Begin Path", missing_cols)
  }
  if(length(missing_cols) > 0) {
    stop(
      "Missing required columns: ", paste(missing_cols, collapse = ", "),
      ". Found columns: ", paste(names(df), collapse = ", ")
    )
  }

  file_names <- as.character(df[[file_name_column]])
  if (file_name_column == "Begin Path") {
    file_names <- basename(file_names)
  }
  file_names <- trimws(file_names)

  std_df <- data.frame(
    File_Name = file_names,
    File_Offset = as.numeric(unlist(df[["File Offset (s)"]])),
    Begin_Time = as.numeric(unlist(df[["Begin Time (s)"]])),
    End_Time = as.numeric(unlist(df[["End Time (s)"]]))
  )
  std_df$Site <- if ("Site" %in% names(df)) {
    toupper(trimws(as.character(df[["Site"]])))
  } else {
    rep(NA_character_, nrow(df))
  }
  std_df$File_Path <- if ("Begin Path" %in% names(df)) {
    as.character(df[["Begin Path"]])
  } else {
    rep(NA_character_, nrow(df))
  }

  # Print unique values after standardization
  message("Unique File_Name values after standardization:")
  print(unique(std_df$File_Name))

  # Handle class information
  if(!is.null(class_column) && class_column %in% names(df)) {
    std_df$Class <- as.character(df[[class_column]])
    message("Using class column: ", class_column)
    message("Found classes: ", paste(unique(std_df$Class), collapse = ", "))

    # CHECK FOR PROBLEMATIC CLASSES AND REPORT THE SOURCE FILE
    for(cls in unique(std_df$Class)) {
      if(grepl("^\\s|\\s$", cls)) {
        warning("PROBLEMATIC CLASS FOUND: '", cls, "' has leading/trailing spaces in FILE: ", table_source)
      }
      if(grepl("[^A-Za-z0-9_]", cls)) {
        warning("SPECIAL CHARACTERS FOUND: Class '", cls, "' has special characters in FILE: ", table_source)
      }
    }
  } else if(!is.null(class_column)) {
    warning("Class column '", class_column, "' not found. Proceeding without class-specific analysis.")
    std_df$Class <- "Unknown"
  } else {
    std_df$Class <- "All"
  }

  if(is_detector) {
    if(score_column %in% names(df)) {
      std_df$Score <- as.numeric(as.character(df[[score_column]]))
      std_df$Score[is.na(std_df$Score)] <- 1.0
      message("Using score column: ", score_column)
    } else {
      message("Score column '", score_column, "' not found. Available columns: ", paste(names(df), collapse = ", "))
      message("Using 1.0 as default score.")
      std_df$Score <- 1.0
    }
  }

  std_df$Duration <- std_df$End_Time - std_df$Begin_Time
  std_df$Abs_Start <- std_df$File_Offset
  std_df$Abs_End <- std_df$File_Offset + std_df$Duration

  return(std_df)
}

##### enable temporal overlap by percentage #####
is_overlap <- function(det, truth, min_overlap_percent = 0, class_specific = FALSE) {
  # First check file names match
  if(is.na(det$File_Name) || det$File_Name == "NA" ||
     is.na(truth$File_Name) || truth$File_Name == "NA") {
    return(FALSE)
  }

  if(det$File_Name != truth$File_Name) {
    return(FALSE)
  }

  # Check class match if class-specific analysis is enabled
  if(class_specific && !is.null(det$Class) && !is.null(truth$Class)) {
    if(det$Class != truth$Class) {
      return(FALSE)
    }
  }

  # Calculate overlap
  overlap_start <- max(det$Abs_Start, truth$Abs_Start)
  overlap_end <- min(det$Abs_End, truth$Abs_End)

  # If no overlap, return FALSE
  if(overlap_end <= overlap_start) {
    return(FALSE)
  }

  # Calculate overlap duration
  overlap_duration <- overlap_end - overlap_start

  # Calculate durations of both events
  det_duration <- det$Abs_End - det$Abs_Start
  truth_duration <- truth$Abs_End - truth$Abs_Start

  # Calculate time overlap percentages relative to both events
  det_overlap_percent <- (overlap_duration / det_duration) * 100
  truth_overlap_percent <- (overlap_duration / truth_duration) * 100

  # Return TRUE if either temporal overlap percentage meets the minimum requirement
  return(det_overlap_percent >= min_overlap_percent ||
           truth_overlap_percent >= min_overlap_percent)
}


##### combine multiple tables #####
combine_tables <- function(table_list, is_detector = TRUE, class_column = NULL, score_column = "Score") {
  if(length(table_list) == 0) {
    stop("Empty table list provided")
  }

  failed_tables <- list()
  processed_tables <- lapply(seq_along(table_list), function(i) {
    df <- table_list[[i]]

    if(is.null(df) || nrow(df) == 0) {
      failed_tables[[length(failed_tables) + 1L]] <<- sprintf(
        "%s: table is empty",
        names(table_list)[i]
      )
      return(NULL)
    }

    tryCatch({
      # GET THE TABLE FILENAME
      table_filename <- names(table_list)[i]
      if(is.null(table_filename) || table_filename == "") {
        table_filename <- paste("table_", i)
      }

      # PASS THE FILENAME TO standardize_table
      df <- standardize_table(df, is_detector, class_column, score_column, table_source = table_filename)
      df$Source_Table <- i
      df$Source_Row <- seq_len(nrow(df))
      return(df)
    }, error = function(e) {
      table_filename <- names(table_list)[i]
      if(is.null(table_filename) || table_filename == "") {
        table_filename <- paste("table_", i)
      }
      failed_tables[[length(failed_tables) + 1L]] <<- sprintf(
        "%s: %s",
        table_filename,
        conditionMessage(e)
      )
      return(NULL)
    })
  })

  valid_tables <- Filter(Negate(is.null), processed_tables)
  if(length(valid_tables) == 0L) {
    details <- if (length(failed_tables) > 0L) {
      paste(failed_tables, collapse = "\n")
    } else {
      "No table-specific errors were recorded."
    }
    stop("No valid data after processing tables:\n", details)
  }

  combined_df <- do.call(rbind, valid_tables)
  if(is.null(combined_df) || nrow(combined_df) == 0L) {
    valid_table_details <- vapply(seq_along(valid_tables), function(i) {
      table_name <- names(table_list)[i]
      if (is.null(table_name) || is.na(table_name) || !nzchar(table_name)) {
        table_name <- paste("table", i)
      }
      table_data <- valid_tables[[i]]
      paste0(
        table_name,
        ": ",
        NROW(table_data),
        " standardized rows; columns: ",
        paste(names(table_data), collapse = ", ")
      )
    }, character(1))
    stop(
      "Standardized tables were produced, but combining them returned no rows. ",
      "Table details:\n",
      paste(valid_table_details, collapse = "\n")
    )
  }
  return(combined_df)
}


##### check if events fall withint schedule file #####
normalize_site <- function(site) {
  toupper(gsub("^[[:space:]]+|[[:space:]]+$", "", as.character(site)))
}

safe_path_component <- function(value) {
  if (length(value) != 1L || is.na(value)) {
    stop("Class label must be a single, non-missing value.")
  }
  component <- gsub("[^A-Za-z0-9_-]+", "_", as.character(value))
  if (!nzchar(component)) {
    return("empty")
  }
  component
}

resolve_event_site <- function(event, schedule) {
  event_site <- normalize_site(event$Site[[1]])
  if (!is.na(event_site) && nzchar(event_site)) {
    return(event_site)
  }

  file_name <- toupper(basename(as.character(event$File_Name[[1]])))
  if (is.na(file_name) || !nzchar(file_name)) {
    return(NA_character_)
  }

  schedule_sites <- unique(normalize_site(schedule$Site))
  matching_sites <- schedule_sites[vapply(
    schedule_sites,
    function(site) grepl(site, file_name, fixed = TRUE),
    logical(1)
  )]
  if (length(matching_sites) == 1L) {
    return(matching_sites[[1]])
  }
  if (length(matching_sites) > 1L) {
    return(NA_character_)
  }

  file_site <- regmatches(
    file_name,
    regexpr("[[:alpha:]]{2}[[:digit:]]{2}[[:alpha:]]", file_name, perl = TRUE)
  )
  if (length(file_site) == 1L && nzchar(file_site)) {
    return(file_site)
  }

  NA_character_
}

is_within_schedule <- function(event, schedule) {
  file_name <- basename(as.character(event$File_Name[[1]]))
  timestamp_match <- regmatches(
    file_name,
    regexpr("[0-9]{8}[_T.-]?[0-9]{6}", file_name, perl = TRUE)
  )
  if (length(timestamp_match) == 0L || timestamp_match == "") {
    return(NA)
  }

  recording_start <- as.POSIXct(
    suppressWarnings(strptime(
      gsub("[_T.-]", "", timestamp_match),
      "%Y%m%d%H%M%S",
      tz = "UTC"
    ))
  )
  if (is.na(recording_start)) {
    return(NA)
  }

  event_site <- resolve_event_site(event, schedule)
  if (is.na(event_site) || !nzchar(event_site)) {
    return(NA)
  }

  event_start <- as.numeric(recording_start) + as.numeric(event$File_Offset[[1]])
  event_end <- event_start + as.numeric(event$Duration[[1]])
  if (!is.finite(event_start) || !is.finite(event_end)) {
    stop("Event has a missing or non-numeric file offset or duration.")
  }

  matching_periods <- which(
    normalize_site(schedule$Site) == event_site
  )
  if (length(matching_periods) == 0L) {
    return(FALSE)
  }

  any(
    event_start < as.numeric(schedule$End_DateTime[matching_periods]) &
      event_end > as.numeric(schedule$Begin_DateTime[matching_periods])
  )
}

filter_events_by_schedule <- function(events, schedule, table_type, report_path = NULL) {
  if (nrow(events) == 0L) {
    return(events)
  }

  file_names <- basename(as.character(events$File_Name))
  unique_files <- unique(file_names)
  file_indices <- match(file_names, unique_files)
  upper_files <- toupper(unique_files)

  timestamp_matches <- regmatches(
    unique_files,
    regexpr("[0-9]{8}[_T.-]?[0-9]{6}", unique_files, perl = TRUE)
  )
  timestamp_matches[!nzchar(timestamp_matches)] <- NA_character_
  recording_starts <- as.POSIXct(
    strptime(
      gsub("[_T.-]", "", timestamp_matches),
      "%Y%m%d%H%M%S",
      tz = ""
    )
  )
  recording_times <- as.numeric(recording_starts)[file_indices]

  event_sites <- normalize_site(events$Site)
  missing_site <- is.na(event_sites) | !nzchar(event_sites)
  schedule_sites <- unique(normalize_site(schedule$Site))
  if (any(missing_site)) {
    inferred_sites <- rep(NA_character_, length(unique_files))
    ambiguous_sites <- rep(FALSE, length(unique_files))
    for (site in schedule_sites) {
      matched_files <- grepl(site, upper_files, fixed = TRUE)
      ambiguous_sites <- ambiguous_sites | (matched_files & !is.na(inferred_sites))
      inferred_sites[matched_files & is.na(inferred_sites)] <- site
    }
    inferred_sites[ambiguous_sites] <- NA_character_
    unresolved_files <- is.na(inferred_sites) & !ambiguous_sites
    filename_sites <- regmatches(
      upper_files[unresolved_files],
      regexpr("[[:alpha:]]{2}[[:digit:]]{2}[[:alpha:]]", upper_files[unresolved_files], perl = TRUE)
    )
    filename_sites[!nzchar(filename_sites)] <- NA_character_
    inferred_sites[unresolved_files] <- filename_sites
    event_sites[missing_site] <- inferred_sites[file_indices[missing_site]]
  }

  site_unrecognized <- is.na(event_sites) | !nzchar(event_sites)
  timestamp_unrecognized <- !is.finite(recording_times)
  identified <- !site_unrecognized & !timestamp_unrecognized
  offsets <- suppressWarnings(as.numeric(events$File_Offset))
  durations <- suppressWarnings(as.numeric(events$Duration))
  invalid_times <- identified & (!is.finite(offsets) | !is.finite(durations))
  if (any(invalid_times)) {
    stop("Event has a missing or non-numeric file offset or duration.")
  }
  event_start <- recording_times + offsets
  event_end <- event_start + durations

  in_schedule <- rep(FALSE, nrow(events))
  verified <- identified
  for (site in schedule_sites) {
    event_indices <- which(verified & event_sites == site)
    if (length(event_indices) == 0L) {
      next
    }

    periods <- which(normalize_site(schedule$Site) == site)
    starts <- as.numeric(schedule$Begin_DateTime[periods])
    ends <- as.numeric(schedule$End_DateTime[periods])
    for (period in seq_along(periods)) {
      overlaps <- event_start[event_indices] < ends[period] &
        event_end[event_indices] > starts[period]
      in_schedule[event_indices[overlaps]] <- TRUE
    }
  }

  unverified <- !verified
  if (any(unverified)) {
    warning(
      sum(unverified), " ", table_type,
      " event(s) excluded because a site and/or ",
      "recording timestamp could not be determined."
    )
    if (!is.null(report_path)) {
      report_rows <- unique(data.frame(
        Table_Type = rep(table_type, sum(unverified)),
        File_Name = as.character(events$File_Name[unverified]),
        File_Path = as.character(events$File_Path[unverified]),
        Site = as.character(events$Site[unverified]),
        Site_Unrecognized = site_unrecognized[unverified],
        Recording_Timestamp_Unrecognized = timestamp_unrecognized[unverified],
        stringsAsFactors = FALSE
      ))
      utils::write.table(
        report_rows,
        file = report_path,
        sep = "\t",
        row.names = FALSE,
        col.names = FALSE,
        append = TRUE,
        quote = TRUE
      )
    }
  }

  events[in_schedule, , drop = FALSE]
}

# is_within_schedule <- function(event, schedule) {
#   # Convert event times to POSIXct
#   event_file <- event$File_Name
#   # Extract date from filename (assuming format contains date)
#   event_date <- sub(".*_(\\d{8})_.*", "\\1", event_file)
#   event_date <- as.Date(event_date, format="%Y%m%d")
#
#   event_start <- as.POSIXct(paste(event_date,
#                                   format(as.POSIXct(event$File_Offset, origin="1970-01-01"), "%H:%M:%S")))
#   event_end <- as.POSIXct(paste(event_date,
#                                 format(as.POSIXct(event$File_Offset + event$Duration, origin="1970-01-01"), "%H:%M:%S")))
#
#   # Check if event falls within any scheduled period
#   for(i in 1:nrow(schedule)) {
#     if(event_start >= schedule$Begin_DateTime[i] &&
#        event_end <= schedule$End_DateTime[i] &&
#        grepl(schedule$Channel[i], event_file)) {
#       return(TRUE)
#     }
#   }
#   return(FALSE)
# }


##### performance evaluation function #####
evaluate_detections <- function(truth_tables, det_tables,
                                schedule_path,
                                score_thresholds = seq(min_threshold, 0.999, thresh_bin),
                                min_overlap_percent = 0,
                                output_dir = NULL,
                                class_column = NULL,      # Class column parameter
                                class_specific = FALSE,   # Enable class-specific analysis
                                score_column = "Confidence",
                                save_tables = "min_threshold_only") {
  # Create output directory if specified
  schedule_report_path <- NULL
  if (!is.null(output_dir)) {
    dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
    schedule_report_path <- file.path(
      output_dir,
      "schedule_filter_unrecognized_files.txt"
    )
    writeLines(
      "Table_Type\tFile_Name\tFile_Path\tSite\tSite_Unrecognized\tRecording_Timestamp_Unrecognized",
      schedule_report_path
    )

    # Create subdirectories for different types of tables
    truth_dir <- file.path(output_dir, "truth_tables")
    detector_dir <- file.path(output_dir, "detector_tables")
    dir.create(truth_dir, showWarnings = FALSE)
    dir.create(detector_dir, showWarnings = FALSE)
  }

  # Check if schedule file exists and read it
  if (!file.exists(schedule_path)) {
    stop("Schedule file not found at: ", schedule_path)
  }

  # Try to read schedule file
  tryCatch({
    schedule <- read.table(schedule_path, header=TRUE, sep="\t", check.names=FALSE)
    message("Successfully read schedule file")
  }, error = function(e) {
    stop("Error reading schedule file: ", e$message)
  })
  required_schedule_columns <- c(
    "Begin Date", "Begin Time", "End Date", "End Time", "Site"
  )
  missing_schedule_columns <- setdiff(required_schedule_columns, names(schedule))
  if (length(missing_schedule_columns) > 0L) {
    stop(
      "Schedule file is missing required columns: ",
      paste(missing_schedule_columns, collapse = ", ")
    )
  }
  schedule$Site <- normalize_site(schedule$Site)
  if (anyNA(schedule$Site) || any(!nzchar(schedule$Site))) {
    stop("Schedule contains a missing or empty site.")
  }

  # Extract just the time portion from the Begin/End Time fields (NEED TO BE SPECIFIC TO SITE ID/CHANNEL)
  schedule$`Begin Time` <- chron::times(schedule$`Begin Time`)
  schedule$`End Time` <- chron::times(schedule$`End Time`)

  # Calculate total monitoring hours from schedule
  schedule$Begin_DateTime <- as.POSIXct(paste(schedule$`Begin Date`, schedule$`Begin Time`),
                                        format="%m/%d/%Y %H:%M:%S")
  schedule$End_DateTime <- as.POSIXct(paste(schedule$`End Date`, schedule$`End Time`),
                                      format="%m/%d/%Y %H:%M:%S")
  if (anyNA(schedule$Begin_DateTime) || anyNA(schedule$End_DateTime)) {
    stop("Could not parse one or more schedule dates or times.")
  }
  if (any(schedule$End_DateTime <= schedule$Begin_DateTime)) {
    stop("Every schedule period must end after it begins.")
  }

  # Diagnostic messages for schedule file
  message("Schedule periods:")
  message("Start: ", schedule$Begin_DateTime)
  message("End: ", schedule$End_DateTime)

  # Calculate total hours
  total_hours <- sum(difftime(schedule$End_DateTime,
                              schedule$Begin_DateTime,
                              units="hours"))

  message("Total monitoring hours: ", round(total_hours, 2))
  message("\nSchedule summary:")
  message("Number of schedule periods: ", nrow(schedule))
  message("First period: ", min(schedule$Begin_DateTime), " to ", min(schedule$End_DateTime)) # need to make these more clear
  message("Last period: ", max(schedule$Begin_DateTime), " to ", max(schedule$End_DateTime)) # need to make these more clear
  message("Total hours calculated: ", round(as.numeric(total_hours), 2))

  if(as.numeric(total_hours) <= 0) {
    stop("Invalid total hours calculated from schedule. Check date/time formats.")
  }

  # Combine and standardize tables for evaluation
  truth_combined <- combine_tables(truth_tables, is_detector = FALSE, class_column = class_column)
  detector_combined <- combine_tables(det_tables, is_detector = TRUE, class_column = class_column, score_column = score_column)
  # crop the table to events that only fall within schedule file

  truth_combined <- filter_events_by_schedule(
    truth_combined, schedule, "truth", schedule_report_path
  )
  detector_combined <- filter_events_by_schedule(
    detector_combined, schedule, "detector", schedule_report_path
  )

  message("After schedule filtering:")
  message("Truth events remaining: ", nrow(truth_combined))
  message("Detector events remaining: ", nrow(detector_combined))

  # NEW: Get unique classes and decide if class-specific analysis should be performed
  all_classes <- unique(c(truth_combined$Class, detector_combined$Class))
  message("Classes found: ", paste(all_classes, collapse = ", "))

  perform_class_analysis <- class_specific && length(all_classes) > 1 && !all(all_classes == "All")

  if(perform_class_analysis) {
    message("Performing class-specific analysis")
    class_results <- list()

    for(class_name in all_classes) {
      message("\n=== Evaluating class: ", class_name, " ===")

      # Filter data for this class
      class_truth <- truth_combined[truth_combined$Class == class_name, ]
      class_detector <- detector_combined[detector_combined$Class == class_name, ]

      message("Truth events for ", class_name, ": ", nrow(class_truth))
      message("Detector events for ", class_name, ": ", nrow(class_detector))

      # Run evaluation for this class
      class_results[[class_name]] <- run_evaluation_core(
        truth_tables, det_tables, class_truth, class_detector,
        score_thresholds, min_overlap_percent, total_hours,
        output_dir, TRUE, paste0("_class_", safe_path_component(class_name)),
        score_column, save_tables, class_name
      )
    }

    # Also run overall evaluation
    overall_results <- run_evaluation_core(
      truth_tables, det_tables, truth_combined, detector_combined,
      score_thresholds, min_overlap_percent, total_hours,
      output_dir, FALSE, "_overall", score_column, save_tables
    )

    return(list(
      overall = overall_results,
      by_class = class_results,
      classes = all_classes
    ))

  } else {
    # Standard evaluation (no classes)
    return(run_evaluation_core(
      truth_tables, det_tables, truth_combined, detector_combined,
      score_thresholds, min_overlap_percent, total_hours,
      output_dir, FALSE, "", score_column, save_tables
    ))
  }
}

##### Core evaluation function #####
run_evaluation_core <- function(truth_tables, det_tables, truth_combined, detector_combined,
                                score_thresholds, min_overlap_percent, total_hours,
                                output_dir, class_specific, suffix = "", score_column = "Score",
                                save_tables = "min_threshold_only", class_name = NULL) {

  # ADD THIS DEBUG AT THE VERY START:
  cat("=== DEBUG run_evaluation_core START ===\n")
  cat("suffix:", suffix, "\n")
  cat("output_dir:", output_dir, "\n")
  cat("save_tables:", save_tables, "\n")
  cat("truth_combined rows:", nrow(truth_combined), "\n")
  cat("detector_combined rows:", nrow(detector_combined), "\n")
  cat("score_thresholds:", paste(score_thresholds, collapse=", "), "\n")

  if(identical(class_name, "pu")) {
    cat("*** THIS IS THE PU CLASS EVALUATION ***\n")
  }

  results <- list()

  # Loop through each threshold
  for(threshold in score_thresholds) {
    cat("=== Evaluating threshold:", threshold, "===\n")

    # Create copies of original tables for threshold bins
    current_truth_tables <- lapply(seq_along(truth_tables), function(i) {
      df <- truth_tables[[i]]
      df$Classification <- rep("", nrow(df))
      scheduled_rows <- truth_combined$Source_Row[
        truth_combined$Source_Table == i
      ]
      df$Classification[scheduled_rows] <- "FN"
      df
    })

    current_det_tables <- lapply(seq_along(det_tables), function(i) {
      df <- det_tables[[i]]
      df$Classification <- rep("", nrow(df))
      scheduled_rows <- detector_combined$Source_Row[
        detector_combined$Source_Table == i
      ]
      df$Classification[scheduled_rows] <- "FP"
      if(score_column %in% names(df)) {
        df$Above_Threshold <- as.numeric(df[[score_column]]) >= threshold
      } else if("Score" %in% names(df)) {
        df$Above_Threshold <- as.numeric(df[["Score"]]) >= threshold
      } else {
        warning("Neither '", score_column, "' nor 'Score' column found in detector table")
        df$Above_Threshold <- rep(TRUE, nrow(df))  # Default to above threshold
      }
      df
    })

    # Filter detections for this threshold
    valid_detections <- detector_combined[detector_combined$Score >= threshold, ]
    cat("Valid detections at threshold", threshold, ":", nrow(valid_detections), "\n")

    # If no detections meet the threshold
    if(nrow(valid_detections) == 0) {
      message("No detections above threshold ", threshold)

      # Save annotated tables (only for minimum threshold)
      if (!is.null(output_dir) && threshold == min(score_thresholds)) {

        # Create subdirectories
        truth_dir <- file.path(output_dir, paste0("truth_tables", suffix))
        detector_dir <- file.path(output_dir, paste0("detector_tables", suffix))
        dir.create(truth_dir, showWarnings = FALSE, recursive = TRUE)
        dir.create(detector_dir, showWarnings = FALSE, recursive = TRUE)

        # Save truth tables (filtered by class)
        for(i in seq_along(current_truth_tables)) {
          table_to_save <- current_truth_tables[[i]]

          # Filter by class if this is a class-specific evaluation
          if(class_specific && grepl("_class_", suffix)) {
            if("species" %in% names(table_to_save)) {
              table_to_save <- table_to_save[table_to_save$species == class_name, ]
            } else if("Class" %in% names(table_to_save)) {
              table_to_save <- table_to_save[table_to_save$Class == class_name, ]
            }
          }

          # Skip if no events for this class
          if(nrow(table_to_save) == 0) next

          original_name <- names(truth_tables)[i]
          if(is.null(original_name) || original_name == "") {
            original_name <- paste0("truth_table_", i)
          } else {
            original_name <- tools::file_path_sans_ext(basename(original_name))
          }

          filename <- paste0(original_name, "_annotated.txt")
          write.table(table_to_save,
                      file = file.path(truth_dir, filename),
                      sep = "\t", row.names = FALSE, quote = FALSE)
        }

        # Save detector tables (filtered by class)
        for(i in seq_along(current_det_tables)) {
          table_to_save <- current_det_tables[[i]]

          # Filter by class if this is a class-specific evaluation
          if(class_specific && grepl("_class_", suffix)) {
            if("species" %in% names(table_to_save)) {
              table_to_save <- table_to_save[table_to_save$species == class_name, ]
            } else if("Class" %in% names(table_to_save)) {
              table_to_save <- table_to_save[table_to_save$Class == class_name, ]
            }
          }

          # Skip if no events for this class
          if(nrow(table_to_save) == 0) next

          original_name <- names(det_tables)[i]
          if(is.null(original_name) || original_name == "") {
            original_name <- paste0("detector_table_", i)
          } else {
            original_name <- tools::file_path_sans_ext(basename(original_name))
          }

          filename <- paste0(original_name, "_annotated.txt")
          write.table(table_to_save,
                      file = file.path(detector_dir, filename),
                      sep = "\t", row.names = FALSE, quote = FALSE)
        }

        cat("Saved class-filtered annotated tables for minimum threshold:", threshold, "\n")
      }



      results[[as.character(threshold)]] <- list(
        threshold = threshold,
        total_truth = nrow(truth_combined),
        total_detections = 0,
        tp_truth = 0,
        fn_truth = nrow(truth_combined),
        tp_det = 0,
        fp_det = 0,
        precision = NA,
        recall = 0,
        fp_per_hour = 0,
        total_hours = as.numeric(total_hours)
      )

      next
    }

    # FAST VECTORIZED OVERLAP DETECTION
    start_time <- Sys.time()
    overlap_results <- find_overlapping_detections_fast(
      valid_detections,
      truth_combined,
      min_overlap_percent,
      class_specific
    )
    end_time <- Sys.time()
    cat("  Overlap detection completed in:", round(as.numeric(end_time - start_time, units="secs"), 2), "seconds\n")

    # Detection-side: TP_det = detections with >=1 overlapping truth event
    tp_det_indices  <- unique(overlap_results$tp_indices)
    if (!is.numeric(tp_det_indices) ||
        anyNA(tp_det_indices) ||
        any(tp_det_indices != as.integer(tp_det_indices)) ||
        any(tp_det_indices < 1L | tp_det_indices > nrow(valid_detections))) {
      stop(
        "Overlap detection returned invalid detection indices (type: ",
        typeof(tp_det_indices),
        "; class: ", paste(class(tp_det_indices), collapse = ", "),
        "; length: ", length(tp_det_indices),
        "; detections: ", nrow(valid_detections),
        "). Expected numeric row indices within the valid detections."
      )
    }
    tp_detections   <- length(tp_det_indices)
    false_positives <- nrow(valid_detections) - tp_detections

    # Truth-side: TP_truth = truth events with >=1 overlapping detection
    matched_truth_indices <- unique(overlap_results$matched_truth)
    tp_truth_events       <- length(matched_truth_indices)
    false_negatives       <- nrow(truth_combined) - tp_truth_events

    precision <- ifelse(tp_detections + false_positives > 0,
                        tp_detections / (tp_detections + false_positives),
                        0)
    recall <- ifelse(nrow(truth_combined) > 0,
                     tp_truth_events / nrow(truth_combined),
                     0)

    # Update classification in original format tables based on matches
    if (tp_detections > 0) {

      matched_detections <- valid_detections[
        tp_det_indices,
        ,
        drop = FALSE
      ]

      for (k in seq_along(current_det_tables)) {

        current_table <- current_det_tables[[k]]

        for (row_idx in seq_len(NROW(matched_detections))) {

          det_file <- matched_detections$File_Name[row_idx]
          det_offset <- matched_detections$File_Offset[row_idx]
          det_begin <- matched_detections$Begin_Time[row_idx]
          det_end <- matched_detections$End_Time[row_idx]
          det_class <- matched_detections$Class[row_idx]

          matches <-
            as.character(current_table[["Begin File"]]) == as.character(det_file) &
            abs(as.numeric(current_table[["File Offset (s)"]]) - det_offset) < 1e-10 &
            abs(as.numeric(current_table[["Begin Time (s)"]]) - det_begin) < 1e-10 &
            abs(as.numeric(current_table[["End Time (s)"]]) - det_end) < 1e-10

          # IMPORTANT: only label a TP if the class also matches.
          # Your raw tables use the column named "species".
          if (class_specific && "species" %in% names(current_table)) {

            class_matches <-
              trimws(as.character(current_table$species)) ==
              trimws(as.character(det_class))

            class_matches[is.na(class_matches)] <- FALSE
            matches <- matches & class_matches
          }

          matches[is.na(matches)] <- FALSE

          if (any(matches)) {
            current_table$Classification[matches] <- "TP"
          }
        }

        current_det_tables[[k]] <- current_table
      }
    }

    if (tp_truth_events > 0) {

      matched_truth <- truth_combined[
        matched_truth_indices,
        ,
        drop = FALSE
      ]

      for (k in seq_along(current_truth_tables)) {

        current_table <- current_truth_tables[[k]]

        for (row_idx in seq_len(NROW(matched_truth))) {

          truth_file <- matched_truth$File_Name[row_idx]
          truth_offset <- matched_truth$File_Offset[row_idx]
          truth_class <- matched_truth$Class[row_idx]

          matches <-
            as.character(current_table[["Begin File"]]) == as.character(truth_file) &
            abs(as.numeric(current_table[["File Offset (s)"]]) - truth_offset) < 1e-10 &
            abs(as.numeric(current_table[["Begin Time (s)"]]) - matched_truth$Begin_Time[row_idx]) < 1e-10 &
            abs(as.numeric(current_table[["End Time (s)"]]) - matched_truth$End_Time[row_idx]) < 1e-10

          # IMPORTANT: only label truth as TP when its class matches.
          if (class_specific && "species" %in% names(current_table)) {

            class_matches <-
              trimws(as.character(current_table$species)) ==
              trimws(as.character(truth_class))

            class_matches[is.na(class_matches)] <- FALSE
            matches <- matches & class_matches
          }

          matches[is.na(matches)] <- FALSE

          if (any(matches)) {
            current_table$Classification[matches] <- "TP"
          }
        }

        current_truth_tables[[k]] <- current_table
      }
    }

    monitoring_hours <- as.numeric(total_hours)
    fp_per_hour <- if(monitoring_hours > 0) {
      false_positives / monitoring_hours
    } else {
      0
    }

    cat("  Threshold", threshold, "results: Precision =", round(precision, 3),
        ", Recall =", round(recall, 3), ", FP/hr =", round(fp_per_hour, 2), "\n")

    results[[as.character(threshold)]] <- list(
      threshold = threshold,
      total_truth = nrow(truth_combined),
      total_detections = nrow(valid_detections),
      tp_truth = tp_truth_events,
      fn_truth = false_negatives,
      tp_det = tp_detections,
      fp_det = false_positives,
      precision = precision,
      recall = recall,
      fp_per_hour = fp_per_hour,
      total_hours = monitoring_hours
    )

    ## Save annotated tables
    # if (!is.null(output_dir)) {
    #   thresh_str <- sprintf("%.2f", threshold)
    #
    #   # Create subdirectories
    #   truth_dir <- file.path(output_dir, paste0("truth_tables", suffix))
    #   detector_dir <- file.path(output_dir, paste0("detector_tables", suffix))
    #   dir.create(truth_dir, showWarnings = FALSE, recursive = TRUE)
    #   dir.create(detector_dir, showWarnings = FALSE, recursive = TRUE)
    #
    #   # Save truth tables
    #   for(i in seq_along(current_truth_tables)) {
    #     original_name <- names(truth_tables)[i]
    #     if(is.null(original_name) || original_name == "") {
    #       original_name <- paste0("truth_table_", i)
    #     } else {
    #       # Remove .txt extension if present and clean up the name
    #       original_name <- tools::file_path_sans_ext(basename(original_name))
    #     }
    #
    #     filename <- paste0(original_name, "_", thresh_str, ".txt")
    #     write.table(current_truth_tables[[i]],
    #                 file = file.path(truth_dir, filename),
    #                 sep = "\t", row.names = FALSE, quote = FALSE)
    #   }
    #
    #   # Save detector tables
    #   for(i in seq_along(current_det_tables)) {
    #     original_name <- names(det_tables)[i]
    #     if(is.null(original_name) || original_name == "") {
    #       original_name <- paste0("detector_table_", i)
    #     } else {
    #       # Remove .txt extension if present and clean up the name
    #       original_name <- tools::file_path_sans_ext(basename(original_name))
    #     }
    #
    #     filename <- paste0(original_name, "_", thresh_str, ".txt")
    #     write.table(current_det_tables[[i]],
    #                 file = file.path(detector_dir, filename),
    #                 sep = "\t", row.names = FALSE, quote = FALSE)
    #   }
    #   if(save_tables == "min_threshold_only") {
    #     cat("Saved annotated tables for minimum threshold:", threshold, "\n")
    #   } else {
    #     cat("Saved annotated tables for threshold:", threshold, "\n")
    #   }
    # }

    # Save annotated tables (only for minimum threshold and filtered by class)
    if (!is.null(output_dir) && threshold == min(score_thresholds)) {

      # Create subdirectories
      truth_dir <- file.path(output_dir, paste0("truth_tables", suffix))
      detector_dir <- file.path(output_dir, paste0("detector_tables", suffix))
      dir.create(truth_dir, showWarnings = FALSE, recursive = TRUE)
      dir.create(detector_dir, showWarnings = FALSE, recursive = TRUE)

      # Save truth tables (filtered by class if this is a class-specific evaluation)
      for(i in seq_along(current_truth_tables)) {
        table_to_save <- current_truth_tables[[i]]

        # Filter by class if this is a class-specific evaluation
        if(class_specific && grepl("_class_", suffix)) {
          if("species" %in% names(table_to_save)) {
            table_to_save <- table_to_save[table_to_save$species == class_name, ]
          } else if("Class" %in% names(table_to_save)) {
            table_to_save <- table_to_save[table_to_save$Class == class_name, ]
          }
        }

        # Skip if no events for this class
        if(nrow(table_to_save) == 0) next

        original_name <- names(truth_tables)[i]
        if(is.null(original_name) || original_name == "") {
          original_name <- paste0("truth_table_", i)
        } else {
          original_name <- tools::file_path_sans_ext(basename(original_name))
        }

        filename <- paste0(original_name, "_annotated.txt")
        write.table(table_to_save,
                    file = file.path(truth_dir, filename),
                    sep = "\t", row.names = FALSE, quote = FALSE)
      }

      # Save detector tables (filtered by class if this is a class-specific evaluation)
      for(i in seq_along(current_det_tables)) {
        table_to_save <- current_det_tables[[i]]

        # Filter by class if this is a class-specific evaluation
        if(class_specific && grepl("_class_", suffix)) {
          if("species" %in% names(table_to_save)) {
            table_to_save <- table_to_save[table_to_save$species == class_name, ]
          } else if("Class" %in% names(table_to_save)) {
            table_to_save <- table_to_save[table_to_save$Class == class_name, ]
          }
        }

        # Skip if no events for this class
        if(nrow(table_to_save) == 0) next

        original_name <- names(det_tables)[i]
        if(is.null(original_name) || original_name == "") {
          original_name <- paste0("detector_table_", i)
        } else {
          original_name <- tools::file_path_sans_ext(basename(original_name))
        }

        filename <- paste0(original_name, "_annotated.txt")
        write.table(table_to_save,
                    file = file.path(detector_dir, filename),
                    sep = "\t", row.names = FALSE, quote = FALSE)
      }

      cat("Saved class-filtered annotated tables for minimum threshold:", threshold, "\n")
    }
  }

  # Convert results to data frames (SAME AS BEFORE)
  metrics_df <- do.call(rbind, lapply(results, function(x) {
    f1_score <- ifelse(is.na(x$precision) || (x$precision + x$recall) == 0,
                       0,
                       2 * (x$precision * x$recall) / (x$precision + x$recall))

    data.frame(
      Threshold = x$threshold,
      Precision = if(is.na(x$precision)) NA else round(x$precision, 3),
      Recall = if(is.na(x$recall)) NA else round(x$recall, 3),
      F1_Score = round(f1_score, 3),
      FP_per_hour = round(x$fp_per_hour, 3)
    )
  }))

  summary_df <- do.call(rbind, lapply(results, function(x) {
    f1_score <- ifelse(is.na(x$precision) || (x$precision + x$recall) == 0,
                       0,
                       2 * (x$precision * x$recall) / (x$precision + x$recall))

    data.frame(
      Threshold = x$threshold,
      Precision = if(is.na(x$precision)) NA else round(x$precision, 3),
      Recall = if(is.na(x$recall)) NA else round(x$recall, 3),
      F1_Score = round(f1_score, 3),
      FP_per_hour = round(x$fp_per_hour, 3),
      Total_Truth = x$total_truth,
      TP_Truth = x$tp_truth,
      FN_Truth = x$fn_truth,
      Total_Detections = x$total_detections,
      TP_Det = x$tp_det,
      FP_Det = x$fp_det,
      Total_Hours = round(x$total_hours, 2)
    )
  }))

  # Generate plots (SAME AS BEFORE)
  plot_data <- metrics_df[!is.na(metrics_df$Precision) & !is.na(metrics_df$Recall), ]

  # Diagnostic: check if plot_data is empty
  if (nrow(plot_data) == 0) {
    cat("WARNING: No valid precision/recall data for plotting (all NA values)\n")
    cat("This may occur if no detections passed the threshold\n")
    return(list(
      metrics = metrics_df,
      summary = summary_df,
      selection_table = metrics_df,
      pr_plot = NULL,
      fphr_plot = NULL
    ))
  }

  pr_plot <- ggplot(plot_data, aes(x = Recall, y = Precision)) +
    geom_line() +
    geom_point(aes(color = Threshold), size = 3) +
    geom_text(aes(label = sprintf("%.1f", Threshold)), nudge_y = 0.02, size = 3) +
    scale_color_gradient(low = "red", high = "green") +
    scale_x_continuous(limits = c(0, 1)) +
    scale_y_continuous(limits = c(0, 1)) +
    labs(title = "Precision-Recall Curve",
         x = "Recall",
         y = "Precision") +
    theme_minimal() +
    theme(legend.position = "none")

  fphr_plot <- ggplot(plot_data, aes(x = FP_per_hour, y = Recall)) +
    geom_line() +
    geom_point(aes(color = Threshold), size = 3) +
    geom_text(aes(label = sprintf("%.1f", Threshold)), nudge_y = 0.02, size = 3) +
    scale_color_gradient(low = "red", high = "green") +
    scale_y_continuous(limits = c(0, 1)) +
    labs(title = "Recall vs False Positives per Hour",
         x = "False Positives per Hour",
         y = "Recall") +
    theme_minimal() +
    theme(legend.position = "none")

  return(list(
    metrics = metrics_df,
    summary = summary_df,
    selection_table = metrics_df,
    pr_plot = pr_plot,
    fphr_plot = fphr_plot
  ))
}

##### fast vectorized overlap detection function #####
find_overlapping_detections_fast <- function(detections, truth_events,
                                             min_overlap_percent = 0,
                                             class_specific = FALSE) {

  # Validate input objects before attempting any row operations
  if (!is.data.frame(detections)) {
    stop("'detections' must be a data frame. Found: ",
         paste(class(detections), collapse = ", "))
  }

  if (!is.data.frame(truth_events)) {
    stop("'truth_events' must be a data frame. Found: ",
         paste(class(truth_events), collapse = ", "))
  }

  required_columns <- c("File_Name", "Abs_Start", "Abs_End")

  missing_det_cols <- setdiff(required_columns, names(detections))
  missing_truth_cols <- setdiff(required_columns, names(truth_events))

  if (length(missing_det_cols) > 0) {
    stop("Detections missing required columns: ",
         paste(missing_det_cols, collapse = ", "))
  }

  if (length(missing_truth_cols) > 0) {
    stop("Truth events missing required columns: ",
         paste(missing_truth_cols, collapse = ", "))
  }

  n_detections <- NROW(detections)
  n_truth <- NROW(truth_events)

  if (is.na(n_detections) || is.na(n_truth)) {
    stop(
      "Invalid input dimensions detected.\n",
      "detections dim: ", paste(dim(detections), collapse = " x "), "\n",
      "truth_events dim: ", paste(dim(truth_events), collapse = " x ")
    )
  }

  if (n_detections == 0L || n_truth == 0L) {
    return(list(
      tp_indices = integer(0),
      matched_truth = integer(0)
    ))
  }

  # Ensure File_Name is character and remove invalid file identifiers.
  detections$File_Name <- as.character(detections$File_Name)
  truth_events$File_Name <- as.character(truth_events$File_Name)

  valid_detection_files <- !is.na(detections$File_Name) &
    nzchar(trimws(detections$File_Name)) &
    detections$File_Name != "NA"

  valid_truth_files <- !is.na(truth_events$File_Name) &
    nzchar(trimws(truth_events$File_Name)) &
    truth_events$File_Name != "NA"

  if (any(!valid_detection_files)) {
    warning(
      "Removing ", sum(!valid_detection_files),
      " detector rows with missing/blank File_Name values."
    )
  }

  if (any(!valid_truth_files)) {
    warning(
      "Ignoring ", sum(!valid_truth_files),
      " truth rows with missing/blank File_Name values."
    )
  }

  # Preserve original row positions so returned indices still index the
  # original detections/truth_events data frames.
  det_valid_idx <- which(valid_detection_files)
  truth_valid_idx <- which(valid_truth_files)

  valid_detection_names <- detections$File_Name[det_valid_idx]
  valid_truth_names <- truth_events$File_Name[truth_valid_idx]

  unique_files <- intersect(
    unique(valid_detection_names),
    unique(valid_truth_names)
  )

  cat("    Processing", length(unique_files),
      "files with potential overlaps\n")

  tp_detection_indices <- integer(0)
  matched_truth_indices <- integer(0)

  for (file_name in unique_files) {

    # Use original/global row positions.
    det_idx_global <- which(
      valid_detection_files & detections$File_Name == file_name
    )

    truth_idx_global <- which(
      valid_truth_files & truth_events$File_Name == file_name
    )

    # drop = FALSE guarantees these remain data frames even with one row.
    file_detections <- detections[det_idx_global, , drop = FALSE]
    file_truth <- truth_events[truth_idx_global, , drop = FALSE]

    n_file_detections <- NROW(file_detections)
    n_file_truth <- NROW(file_truth)

    # Explicit diagnostic if an unusual malformed object appears.
    if (is.na(n_file_detections) || is.na(n_file_truth)) {
      stop(
        "Invalid per-file subset created for file: ", file_name, "\n",
        "file_detections class: ", paste(class(file_detections), collapse = ", "), "\n",
        "file_detections dim: ", paste(dim(file_detections), collapse = " x "), "\n",
        "file_truth class: ", paste(class(file_truth), collapse = ", "), "\n",
        "file_truth dim: ", paste(dim(file_truth), collapse = " x ")
      )
    }

    if (n_file_detections == 0L || n_file_truth == 0L) {
      next
    }

    for (i in seq_len(n_file_detections)) {

      det_start <- file_detections$Abs_Start[i]
      det_end <- file_detections$Abs_End[i]

      if (is.na(det_start) || is.na(det_end) ||
          !is.finite(det_start) || !is.finite(det_end)) {
        next
      }

      det_duration <- det_end - det_start

      if (det_duration <= 0) {
        next
      }

      det_global_idx <- det_idx_global[i]

      for (j in seq_len(n_file_truth)) {

        truth_start <- file_truth$Abs_Start[j]
        truth_end <- file_truth$Abs_End[j]

        if (is.na(truth_start) || is.na(truth_end) ||
            !is.finite(truth_start) || !is.finite(truth_end)) {
          next
        }

        truth_duration <- truth_end - truth_start

        if (truth_duration <= 0) {
          next
        }

        # Do class comparison before calculating/reporting a match.
        if (class_specific) {
          det_class <- file_detections$Class[i]
          truth_class <- file_truth$Class[j]

          if (is.na(det_class) || is.na(truth_class) ||
              det_class != truth_class) {
            next
          }
        }

        overlap_start <- max(det_start, truth_start)
        overlap_end <- min(det_end, truth_end)

        if (overlap_end <= overlap_start) {
          next
        }

        overlap_duration <- overlap_end - overlap_start

        det_overlap_percent <-
          (overlap_duration / det_duration) * 100

        truth_overlap_percent <-
          (overlap_duration / truth_duration) * 100

        if (det_overlap_percent >= min_overlap_percent ||
            truth_overlap_percent >= min_overlap_percent) {

          tp_detection_indices <- c(
            tp_detection_indices,
            det_global_idx
          )

          matched_truth_indices <- c(
            matched_truth_indices,
            truth_idx_global[j]
          )
        }
      }
    }
  }

  return(list(
    tp_indices = unique(tp_detection_indices),
    matched_truth = unique(matched_truth_indices)
  ))
}

# Function to save plots
save_plots <- function(results, output_dir, suffix = "") {
  cat("\n=== DEBUG: Entering save_plots() ===\n")
  cat("output_dir:", output_dir, "\n")
  cat("suffix:", suffix, "\n")

  # Create output directory if needed
  if (!dir.exists(output_dir)) {
    cat("Creating directory:", output_dir, "\n")
    if (!dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)) {
      warning("Could not create plot output directory: ", output_dir)
      return(NULL)
    }
  }

  cat("Directory exists. Checking for plot objects...\n")

  # Check if plots exist in results
  cat("pr_plot is NULL?", is.null(results$pr_plot), "\n")
  cat("fphr_plot is NULL?", is.null(results$fphr_plot), "\n")

  if (is.null(results$pr_plot)) {
    cat("WARNING: No PR plot found in results object\n")
    return(NULL)
  }

  if (is.null(results$fphr_plot)) {
    cat("WARNING: No FP/hour plot found in results object\n")
    return(NULL)
  }

  timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")

  # Save PR curve with error handling
  pr_filename <- file.path(output_dir, paste0("precision_recall_curve", suffix, "_", timestamp, ".png"))
  cat("Attempting to save PR plot to:", pr_filename, "\n")
  tryCatch({
    result <- ggsave(pr_filename, results$pr_plot, width = 10, height = 8, dpi = 300)
    cat("ggsave returned:", result, "\n")
    if (file.exists(pr_filename)) {
      message("✓ Saved PR plot: ", pr_filename)
    } else {
      cat("! File does not exist after ggsave:", pr_filename, "\n")
    }
  }, error = function(e) {
    cat("ERROR saving PR plot:", e$message, "\n")
  })

  # Save FP/hour plot with error handling
  fphr_filename <- file.path(output_dir, paste0("recall_vs_fphour", suffix, "_", timestamp, ".png"))
  cat("Attempting to save FP/hour plot to:", fphr_filename, "\n")
  tryCatch({
    result <- ggsave(fphr_filename, results$fphr_plot, width = 10, height = 8, dpi = 300)
    cat("ggsave returned:", result, "\n")
    if (file.exists(fphr_filename)) {
      message("✓ Saved FP/hour plot: ", fphr_filename)
    } else {
      cat("! File does not exist after ggsave:", fphr_filename, "\n")
    }
  }, error = function(e) {
    cat("ERROR saving FP/hour plot:", e$message, "\n")
  })

  cat("=== DEBUG: Exiting save_plots() ===\n\n")
  return(list(pr_file = pr_filename, fphr_file = fphr_filename))
}



# Choice between the current and the previous airports data, and messages about results that differ.
# Set with options(airportr.data = "2019"). With "current" there are no messages.

get_airports <- function() {
  if (use_2019_data()) airportr::airports_2019 else airportr::airports
}

use_2019_data <- function() {
  choice <- getOption("airportr.data", "current")
  if (length(choice) != 1 || !choice %in% c("current", "2019")) {
    stop("The option airportr.data must be \"current\" or \"2019\".", call. = FALSE)
  }
  choice == "2019"
}

.onAttach <- function(libname, pkgname) {
  if (is.null(getOption("airportr.data"))) {
    packageStartupMessage(
      "The airports data in airportr is new since version 0.3.0, so some results differ.\n",
      "For the previous data, use options(airportr.data = \"2019\"). See ?airports_2019."
    )
  }
}

# TRUE the first time that a session asks about each key, if messages are wanted
is_news <- function(key) {
  if (!is.null(getOption("airportr.data"))) {
    return(rep(FALSE, length(key)))
  }
  new <- !key %in% .airportr_env$seen
  .airportr_env$seen <- c(.airportr_env$seen, key[new])
  new
}

data_message <- function(lines) {
  if (length(lines) > MAX_SUGGESTIONS) {
    lines <- c(lines[seq_len(MAX_SUGGESTIONS)], paste("and", length(lines) - MAX_SUGGESTIONS, "more"))
  }
  message("New airports data in airportr 0.3.0 changes this result:\n",
          paste0("  ", lines, collapse = "\n"),
          "\nFor the previous data, use options(airportr.data = \"2019\"). See ?airports_2019.")
}

# Row of the only airport with each code or name
match_single <- function(x, values) {
  values[values %in% c(MISSING_CODE, values[duplicated(values)])] <- NA
  match(x, values, incomparables = NA)
}

# Message if a looked up airport has other values in the given columns than in the previous data
note_changed_airports <- function(input, type, columns) {
  input <- unique(as.character(input))
  if (type != "name") {
    input <- toupper(input)
  }
  input <- input[is_news(paste(paste(c(type, columns), collapse = " "), input))]
  if (length(input) == 0) {
    return(invisible())
  }

  column <- if (type == "name") "Name" else type
  new <- airportr::airports
  old <- airportr::airports_2019
  new <- new[match_single(current_value(input, type), new[[column]]), ]
  old <- old[match_single(input, old[[column]]), ]
  known <- !is.na(new$Name) & !is.na(old$Name)

  changes <- lapply(setdiff(columns, "Longitude"), function(x) {
    if (x == "Latitude") {
      changed <- new$Latitude != old$Latitude | new$Longitude != old$Longitude
      text <- rep("location changed", length(input))
    } else {
      changed <- !mapply(identical, new[[x]], old[[x]])
      label <- if (x %in% c("IATA", "ICAO")) x else tolower(x)
      text <- paste(label, "was", ifelse(old[[x]] %in% c(MISSING_CODE, NA), "missing", old[[x]]))
    }
    ifelse(known & changed, text, NA_character_)
  })
  lines <- vapply(seq_along(input), function(i) {
    parts <- vapply(changes, `[`, character(1), i)
    paste(parts[!is.na(parts)], collapse = ", ")
  }, character(1))
  changed <- nzchar(lines)
  if (any(changed)) {
    data_message(paste0(input[changed], ": ", lines[changed]))
  }
  invisible()
}

# Message if a search finds other airports than in the previous data
# search is a function that takes the airports data and returns the matching rows
note_changed_search <- function(what, search) {
  if (!is_news(paste("search", what))) {
    return(invisible())
  }
  new <- search(airportr::airports)
  old <- search(airportr::airports_2019)
  added <- !new$`OpenFlights ID` %in% old$`OpenFlights ID`
  gone <- !old$`OpenFlights ID` %in% new$`OpenFlights ID`
  lines <- c(if (any(added)) paste("added:", new$Name[added]),
             if (any(gone)) paste("no longer found:", old$Name[gone]))
  if (length(lines) > 0) {
    data_message(lines)
  }
  invisible()
}

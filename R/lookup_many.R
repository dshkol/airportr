# Look up several values at once, input_type is NULL if it has to be guessed for each value
lookup_many <- function(input, input_type, output_type) {
  airports <- get_airports()
  input <- as.character(input)
  # A missing value or code is no error in a vector
  input[input %in% MISSING_CODE] <- NA

  validate_types(if (is.null(input_type)) "name" else input_type, output_type)
  if (is.null(input_type)) {
    # All codes have 3 or 4 characters and all names have more. The type stays NA for
    # values that can be neither, such as "" or "Lima" (see detect_input_type())
    is_code_case <- input == toupper(input) | input == tolower(input)
    type <- rep(NA_character_, length(input))
    type[is_code_case & nchar(input) == IATA_CODE_LENGTH] <- "IATA"
    type[is_code_case & nchar(input) == ICAO_CODE_LENGTH] <- "ICAO"
    type[!is.na(input) & nchar(input) > ICAO_CODE_LENGTH] <- "name"
    if (output_type == "name" && any(type == "name", na.rm = TRUE)) {
      stop("Output type needs to be specified if airport name is supplied where code is expected.", call. = FALSE)
    }
  } else {
    type <- rep(input_type, length(input))
  }

  output_column <- switch(output_type, name = "Name", city = "City", output_type)
  row <- rep(NA_integer_, length(input))
  for (column in unique(type[!is.na(input) & !is.na(type)])) {
    values <- airports[[if (column == "name") "Name" else column]]
    # A name of several airports has no unique result
    values[values %in% values[duplicated(values)]] <- NA
    selected <- which(type == column & !is.na(input))
    wanted <- if (column == "name") input[selected] else toupper(input[selected])
    wanted <- current_value(wanted, column)
    row[selected] <- match(wanted, values)
    note_changed_airports(input[selected], column, output_column)
  }

  unmatched <- unique(input[is.na(row) & !is.na(input)])
  if (length(unmatched) > 0) {
    shown <- paste0("\"", unmatched[seq_len(min(10, length(unmatched)))], "\"", collapse = ", ")
    if (length(unmatched) > 10) {
      shown <- paste0(shown, " and ", length(unmatched) - 10, " more")
    }
    warning("No single matching airport for: ", shown, call. = FALSE)
  }

  missing_code_to_na(airports[[output_column]][row])
}

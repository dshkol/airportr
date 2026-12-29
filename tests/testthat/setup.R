# No messages about changed results, except in test-data-version.R
options(airportr.data = "current")

# Run code with the airportr.data option, as in a session that has shown no messages yet
with_data <- function(choice, code) {
  old <- options(airportr.data = choice)
  on.exit(options(old))
  .airportr_env$seen <- NULL
  force(code)
}

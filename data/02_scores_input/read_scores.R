# Source this file to import model scores. It never trains or changes the app.
read_risk_scores <- function(path) {
  # R on Windows can inherit an unsupported C.UTF-8 locale from a launcher.
  # Select the available UTF-8 locale while parsing Chinese names and restore it.
  if (.Platform$OS.type == "windows") {
    previous_locale <- Sys.getlocale("LC_CTYPE")
    invisible(Sys.setlocale("LC_CTYPE", "English_United States.utf8"))
    on.exit(suppressWarnings(Sys.setlocale("LC_CTYPE", previous_locale)), add = TRUE)
  }
  scores <- read.csv(path, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
  stopifnot(all(c("store_uid", "predicted_risk", "as_of", "prediction_task") %in% names(scores)),
            !anyDuplicated(scores$store_uid),
            all(is.finite(scores$predicted_risk)),
            all(scores$predicted_risk >= 0 & scores$predicted_risk <= 1))
  scores
}

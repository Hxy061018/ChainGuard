needed <- c("shiny", "shinydashboard", "DT", "tidyverse", "leaflet", "sf")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]

if (length(missing)) {
  install.packages(missing, repos = "https://cloud.r-project.org")
} else {
  cat("All packages already installed.\n")
}

cat("Setup complete. Run app.R in RStudio or use shiny::runApp(\".\").\n")

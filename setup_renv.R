# Initialize renv for the project
# Run this script once to set up the renv environment

if (!requireNamespace("renv", quietly = TRUE)) {
  install.packages("renv")
}

# Initialize renv
renv::init(bare = TRUE)

# Install all required packages
packages <- c(
  "shiny",
  "bslib",
  "htmltools",
  "jsonlite",
  "swephR",
  "lutz",
  "tidygeocoder",
  "dplyr",
  "glue",
  "shinyjs",
  "lubridate"
)

message("Installing required packages...")
for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    message(paste("Installing", pkg, "..."))
    install.packages(pkg)
  }
}

# Create snapshot
message("Creating renv snapshot...")
renv::snapshot()

message("renv setup complete!")
message("All dependencies are now tracked in renv.lock")

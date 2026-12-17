# ============================================================
#  WaveST web application - install the R packages it uses
#  Run once:  source("install_packages.R")      (R >= 4.1)
# ============================================================
options(timeout = max(1200, getOption("timeout")))   # slow networks: allow 20 min per download
pkgs <- c("shiny", "bslib", "DT", "plotly", "shinycssloaders", "readxl", "openxlsx", "lubridate",
          "forecast", "neuralnet", "wavelets")
mirrors <- c("https://cloud.r-project.org", "https://cran.rstudio.com", "https://mirror.niser.ac.in/cran")

have <- function(p) vapply(p, requireNamespace, logical(1), quietly = TRUE)
for (repo in mirrors) {
  missing <- pkgs[!have(pkgs)]
  if (!length(missing)) break
  message("\nInstalling from ", repo, ": ", paste(missing, collapse = ", "))
  # dependencies = NA: only the packages that are really needed
  try(install.packages(missing, repos = repo, dependencies = NA))
}
ok <- have(pkgs)
print(data.frame(package = pkgs, installed = ok), row.names = FALSE)
if (all(ok)) message("All packages are installed. Start the app with: shiny::runApp()") else
  message("Still missing: ", paste(pkgs[!ok], collapse = ", "),
          "\nCheck the internet connection (or proxy) and run source(\"install_packages.R\") again.")

# Generates default.nix for the llmpublic development shell.
# Run with: Rscript default.R   (requires the rix package). Add packages to DESCRIPTION, not here.

library(rix)

# The package list comes from DESCRIPTION (Imports and Suggests), its one home.
# Base packages such as utils ship with R and are not Nix packages.
desc <- read.dcf("DESCRIPTION", fields = c("Imports", "Suggests"))
deps <- unlist(strsplit(desc[!is.na(desc)], ","))
deps <- trimws(sub("\\(.*\\)", "", deps))
deps <- setdiff(deps[nzchar(deps)], rownames(installed.packages(priority = "base")))

# Development tools: needed in the shell, not by the package, so not in DESCRIPTION.
dev_pkgs <- c("devtools", "roxygen2")

r_pkgs <- sort(unique(c(deps, dev_pkgs)))

rix(
  date = "2026-10-13",
  project_path = ".",
  overwrite = TRUE,
  r_pkgs = r_pkgs,
  system_pkgs = NULL,
  ide = "none"
)

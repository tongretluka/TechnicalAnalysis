# BDA400 Assignment 2 - package setup
# Student: Tongret Pwaspo
# Run this once. It only installs what is missing.

needed <- c("quantmod", "TTR", "xts", "zoo")
missing <- needed[!needed %in% rownames(installed.packages())]

if (length(missing) > 0) {
  install.packages(missing, repos = "https://cran.rstudio.com/")
}

# Load each one to prove it works, then print the version
for (pkg in needed) {
  suppressPackageStartupMessages(library(pkg, character.only = TRUE))
  cat(sprintf("%-9s version %s loaded\n", pkg, packageVersion(pkg)))
}

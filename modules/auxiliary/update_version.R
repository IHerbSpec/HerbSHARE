################################################################################
#'@title Update the date of the last update before deploying
################################################################################

# Run from the project folder before deploying:
# Rscript update_version.R
#
# The version is changed by hand in DESCRIPTION (Version:)

#-------------------------------------------------------------------------------
# Date of deployment
today <- format(Sys.Date(), "%Y-%m-%d")

#-------------------------------------------------------------------------------
# DESCRIPTION
description <- readLines("DESCRIPTION", encoding = "UTF-8")
description <- sub("^Date: .*$", paste0("Date: ", today), description)
writeLines(description, "DESCRIPTION", useBytes = TRUE)

version <- read.dcf("DESCRIPTION", fields = "Version")[1]

#-------------------------------------------------------------------------------
# README
readme <- readLines("README.md", encoding = "UTF-8")
readme <- sub("^\\*\\*Version .*\\*\\* \\| \\*\\*Last Updated:\\*\\* .*$",
              paste0("**Version ", version, "** | **Last Updated:** ", today),
              readme)
writeLines(readme, "README.md", useBytes = TRUE)

message("HerbSHARE version ", version, " | Last updated: ", today)

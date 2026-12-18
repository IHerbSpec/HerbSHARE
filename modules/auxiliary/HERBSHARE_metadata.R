################################################################################
#'@title Script to process and retrieve GBIF and create database
################################################################################

#-------------------------------------------------------------------------------
#'@Libraries

library(data.table)
library(rgbif)
library(tidygeocoder)

#-------------------------------------------------------------------------------
#'@Source-code

source("modules/auxiliary/read_spectra.R")

# Collapse repeated quotes after reading.
fix_quotes <- function(dt) {
  for(col in names(dt)) {
    if(is.character(dt[[col]])) {
      set(dt, j = col, value = gsub('"{2,}', '"', dt[[col]]))
    }
  }
  dt
}

#-------------------------------------------------------------------------------
#'@Compile-file-metadata

#' Combine metadata files from different digitization projects

read_metadata <- function(folder, pattern = "\\.csv$") {
  
  files <- list.files(folder, pattern = pattern, full.names = TRUE)
  
  # Read all files into a list of data.tables
  dt_list <- lapply(files, function(x) fix_quotes(fread(x)))
  
  # Get all unique column names across files
  all_cols <- unique(unlist(lapply(dt_list, names)))
  
  # Add missing columns to each data.table
  dt_list <- lapply(dt_list, function(dt) {
    missing_cols <- setdiff(all_cols, names(dt))
    if (length(missing_cols) > 0) {
      dt[, (missing_cols) := NA]
    }
    # Reorder columns so all tables match
    setcolorder(dt, all_cols)
    dt
  })
  
  # Combine all aligned tables
  combined_dt <- rbindlist(dt_list, use.names = TRUE, fill = TRUE)
  
  return(combined_dt)
}

IHerbSpec_metadata <- read_metadata("data/01-spectra/01-metadata")
IHerbSpec_metadata <- cbind(rowID = 1:nrow(IHerbSpec_metadata), IHerbSpec_metadata)
IHerbSpec_metadata[IHerbSpec_metadata == ""] <- NA
fwrite(IHerbSpec_metadata, "data/01-spectra/IHerbSpec_metadata.csv")

# Total
# - 31256

#-------------------------------------------------------------------------------
#'@GBIF-records-search

#' Get GIBF information of specimens by pairing specimenID

# Read IHerbSpec metadata
IHerbSpec_metadata <- fix_quotes(fread("data/01-spectra/IHerbSpec_metadata.csv"))
IHerbSpec_metadata[IHerbSpec_metadata == ""] <- NA

# Read herbaria locations
herbaria_location <- fread("data/01-herbaria_locations/hebaria_locations.csv")

# GBIF columns to keep
keep <- c("gbifID","institutionCode","catalogNumber",
          "continent", "countryCode", "higherGeography", "stateProvince",
          "locality", "decimalLatitude","decimalLongitude",
          "species","genus","family","order","class",
          "eventDate", "year", "month", "day", "recordedBy",
          "references",
          "accessRights", "license", "rightsHolder",
          "datasetKey")

# API search function
api_search <- function(catalogNumber,
                       institutionCode) {

  p <- pred_and(pred_in("catalogNumber", catalogNumber),
                pred_in("institutionCode", institutionCode))

  creds <- Sys.getenv(c("GBIF_USER", "GBIF_PWD", "GBIF_EMAIL"))
  if (any(!nzchar(creds))) {
    stop("Missing GBIF credentials: set ",
         paste(names(creds)[!nzchar(creds)], collapse = ", "),
         " in .Renviron and restart R.")
  }

  key <- occ_download(p,
                      user = creds[["GBIF_USER"]],
                      pwd = creds[["GBIF_PWD"]],
                      email = creds[["GBIF_EMAIL"]])
  
  # Wait for completion
  occ_download_wait(key)
  
  # Fetch the zip and import to R as a data.table
  zip_path <- occ_download_get(key, path = "data/01-gbif", overwrite = TRUE)
  gbif_downloaded <- as.data.table(occ_download_import(zip_path))
  
  # Keep only columns you want
  gbif_keep <- gbif_downloaded[, ..keep]

  # Dataset citations (one dataset/<datasetKey>.xml per dataset in the zip)
  xml_files <- grep("^dataset/.*\\.xml$", unzip(zip_path, list = TRUE)$Name, value = TRUE)
  citations <- data.table(datasetKey = sub("^dataset/(.*)\\.xml$", "\\1", xml_files))
  citations$datasetCitation <- sapply(xml_files, function(x) {
    xml <- paste(readLines(unz(zip_path, x), encoding = "UTF-8", warn = FALSE), collapse = " ")
    citation <- regmatches(xml, regexpr("<citation[^>]*>[^<]*</citation>", xml))
    citation <- gsub("<[^>]*>", "", citation)
    citation <- gsub("&amp;", "&", citation)
    # Remove the access date
    sub(" accessed via GBIF\\.org on [0-9-]+\\.?$", "", citation)
  })

  gbif_keep$datasetCitation <- citations$datasetCitation[match(gbif_keep$datasetKey, citations$datasetKey)]

  return(gbif_keep)
  
}

# Clean records for API search
api_file <- unique(IHerbSpec_metadata[, .(catalogNumber, institutionCode)])
api_file <- api_file[!is.na(catalogNumber)]
api_file <- api_file[!is.na(institutionCode)]

# Previous run: specimens already found in GBIF
gbif_previous <- NULL
if(file.exists("data/02-organized/HERBSHARE_metadata.csv")) {
  gbif_previous <- fix_quotes(fread("data/02-organized/HERBSHARE_metadata.csv"))

  # Previous files without dataset citations are not used (full search once)
  if(!"datasetCitation" %in% names(gbif_previous)) {
    gbif_previous <- NULL
  } else {
    gbif_previous <- gbif_previous[inGBIF == TRUE & !is.na(rowID), c(keep, "datasetCitation"), with = FALSE]
    gbif_previous <- unique(gbif_previous)
    gbif_previous <- gbif_previous[api_file, on = c("catalogNumber", "institutionCode"), nomatch = NULL]
  }
}

# Search only new specimens or specimens not found before
api_search_file <- api_file
if(!is.null(gbif_previous)) {
  api_search_file <- api_file[!gbif_previous, on = c("catalogNumber", "institutionCode")]
}

# Do search (all institutions, so Harvard barcodes under other codes are found)
gbif_file <- NULL
if(nrow(api_search_file) > 0) {
  gbif_file <- api_search(catalogNumber = api_search_file$catalogNumber,
                          institutionCode = api_file$institutionCode)

  # GBIF search is not case sensitive
  idx <- match(toupper(gbif_file$catalogNumber), toupper(api_file$catalogNumber))
  gbif_file$catalogNumber[!is.na(idx)] <- api_file$catalogNumber[idx[!is.na(idx)]]

  # Remove records already found in the previous run
  if(!is.null(gbif_previous)) {
    gbif_file <- gbif_file[!gbif_previous, on = c("catalogNumber", "institutionCode")]
  }
}

# Add records found in the previous run
gbif_file <- rbind(gbif_previous, gbif_file, fill = TRUE)

# Found inGBIF
gbif_file$inGBIF <- TRUE

# Merge metadata of spectra and GBIF
HERBSHARE_metadata <- merge(gbif_file,
                            IHerbSpec_metadata,
                            by = c("catalogNumber", "institutionCode"),
                            all.x = TRUE,
                            all.y = TRUE)

# inGBIF FALSE
HERBSHARE_metadata[is.na(inGBIF), inGBIF := FALSE]

# Clean and order metadata
HERBSHARE_metadata[HERBSHARE_metadata == ""] <- NA
setcolorder(HERBSHARE_metadata, c("rowID", setdiff(names(HERBSHARE_metadata), "rowID")))
HERBSHARE_metadata <- HERBSHARE_metadata[order(rowID)]

# Export file
fwrite(HERBSHARE_metadata, "data/02-organized/HERBSHARE_metadata.csv")

#-------------------------------------------------------------------------------
#'@Cleaning-HERBSHARE_metadata

# Select no matching
HERBSHARE_missing <- HERBSHARE_metadata[is.na(rowID)]
HERBSHARE_missing <- HERBSHARE_missing[, -1]
HERBSHARE_missing <- HERBSHARE_missing[, c(keep, "datasetCitation"), with = FALSE]
HERBSHARE_missing[HERBSHARE_missing == ""] <- NA

# Only Harvard barcodes can match by catalogNumber alone (shared across codes)
HUH_codes <- c("A", "GH", "ECON", "NEBC", "AMES", "FH")
HERBSHARE_missing <- HERBSHARE_missing[grepl("^barcode-", catalogNumber) & institutionCode %in% HUH_codes]

# Select matching
HERBSHARE_metadata <- HERBSHARE_metadata[!is.na(rowID)]
HERBSHARE_metadata[HERBSHARE_metadata == ""] <- NA

# Columns to fill
fill_cols <- setdiff(intersect(names(HERBSHARE_metadata), names(HERBSHARE_missing)),
                     c(HERBSHARE_missing[,-2]))

# Harvard flag, so only Harvard specimens are filled
HERBSHARE_missing$HUH <- TRUE
HERBSHARE_metadata$HUH <- HERBSHARE_metadata$institutionCode %in% HUH_codes

# Fill missing values
HERBSHARE_metadata[HERBSHARE_missing,
                    (fill_cols) := Map(fcoalesce,
                                       mget(fill_cols),
                                       mget(paste0("i.", fill_cols))
                                       ),
                    on = c("catalogNumber", "HUH")]

HERBSHARE_metadata$HUH <- NULL

# Filled specimens are also in GBIF
HERBSHARE_metadata[!is.na(gbifID), inGBIF := TRUE]

# Export file
fwrite(HERBSHARE_metadata, "data/02-organized/HERBSHARE_metadata.csv")

#-------------------------------------------------------------------------------
#'@Search-locations

# Read HERBSHARE_metadata
HERBSHARE_metadata <- fix_quotes(fread("data/02-organized/HERBSHARE_metadata.csv"))
HERBSHARE_metadata[HERBSHARE_metadata == ""] <- NA
gbif_file <- HERBSHARE_metadata

# Get location function
get_coords <- function(gbif_file, herbaria_location) {
  
  pad_to <- function(x, n) {
    if(length(x) >= n) return(x[seq_len(n)])
    c(x, rep(NA_real_, n - length(x)))
  }
  
  # pass 1 — higherGeography
  na_coordinates <- is.na(gbif_file$decimalLatitude)
  na_gbif_file <- gbif_file[na_coordinates, ]
  
  if(nrow(na_gbif_file) > 0) {
    
    parts <- strsplit(as.character(na_gbif_file$higherGeography), ";")
    max_len <- max(lengths(parts))
    
    mat <- t(sapply(parts, function(x) {
      x <- x[x != ""]
      length(x) <- max_len
      x
    }))
    
    continent <- mat[, 1]
    country <- mat[, 2]
    state <- mat[, 3]
    county <- mat[, 4]
    
    loc_city <- geo(street = na_gbif_file$locality,
                    county = county,
                    state = state,
                    country = country,
                    method = "osm")
    
    # pad to exactly the number of NAs
    lat1  <- pad_to(loc_city$lat,  sum(na_coordinates))
    long1 <- pad_to(loc_city$long, sum(na_coordinates))
    
    gbif_file$decimalLatitude[na_coordinates]  <- lat1
    gbif_file$decimalLongitude[na_coordinates] <- long1
    
  }
  
  # pass 2 — higherGeography
  na_coordinates <- is.na(gbif_file$decimalLatitude)
  na_gbif_file <- gbif_file[na_coordinates, ]
  
  if(nrow(na_gbif_file) > 0) {
    
    parts <- strsplit(as.character(na_gbif_file$higherGeography), ";")
    max_len <- max(lengths(parts))
    
    mat <- t(sapply(parts, function(x) {
      x <- x[x != ""]
      length(x) <- max_len
      x
    }))
    
    continent <- mat[, 1]
    country <- mat[, 2]
    state <- mat[, 3]
    county <- mat[, 4]
    
    loc_city <- geo(county = county,
                    state = state,
                    country = country,
                    method = "osm")
    
    # pad to exactly the number of NAs
    lat1  <- pad_to(loc_city$lat,  sum(na_coordinates))
    long1 <- pad_to(loc_city$long, sum(na_coordinates))
    
    gbif_file$decimalLatitude[na_coordinates]  <- lat1
    gbif_file$decimalLongitude[na_coordinates] <- long1
    
  }
  
  # pass 3 — city + state + country
  na_coordinates <- is.na(gbif_file$decimalLatitude)
  na_gbif_file <- gbif_file[na_coordinates, ]
  
  if(nrow(na_gbif_file) > 0) {
    
    loc_city <- geo(city = na_gbif_file$locality,
                    state = na_gbif_file$stateProvince,
                    country = na_gbif_file$countryCode,
                    method = "osm")
    
    # pad to exactly the number of NAs
    lat1  <- pad_to(loc_city$lat,  sum(na_coordinates))
    long1 <- pad_to(loc_city$long, sum(na_coordinates))
    
    gbif_file$decimalLatitude[na_coordinates]  <- lat1
    gbif_file$decimalLongitude[na_coordinates] <- long1
    
  }
  
  # pass 4 — state + country for any still-missing rows
  na_coordinates <- is.na(gbif_file$decimalLatitude)
  na_gbif_file <- gbif_file[na_coordinates, ]
  
  if(nrow(na_gbif_file) > 0) {
    
    loc_state <- geo(state = na_gbif_file$stateProvince,
                     country = na_gbif_file$countryCode,
                     method  = "osm")
    
    lat2  <- pad_to(loc_state$lat,  sum(na_coordinates))
    long2 <- pad_to(loc_state$long, sum(na_coordinates))
    
    # Only fill where still NA
    idx <- which(na_coordinates)
    fill_lat  <- is.na(gbif_file$decimalLatitude[idx])
    fill_long <- is.na(gbif_file$decimalLongitude[idx])
    
    gbif_file$decimalLatitude[idx[fill_lat]]  <- lat2[fill_lat]
    gbif_file$decimalLongitude[idx[fill_long]] <- long2[fill_long]
    
  }
  
  # pass 5 — Country for any still-missing rows
  na_coordinates <- is.na(gbif_file$decimalLatitude)
  na_gbif_file <- gbif_file[na_coordinates, ]
  
  if(nrow(na_gbif_file) > 0) {
    
    loc_state <- geo(country = na_gbif_file$countryCode,
                     method  = "osm")
    
    lat2  <- pad_to(loc_state$lat,  sum(na_coordinates))
    long2 <- pad_to(loc_state$long, sum(na_coordinates))
    
    # Only fill where still NA
    idx <- which(na_coordinates)
    fill_lat  <- is.na(gbif_file$decimalLatitude[idx])
    fill_long <- is.na(gbif_file$decimalLongitude[idx])
    
    gbif_file$decimalLatitude[idx[fill_lat]]  <- lat2[fill_lat]
    gbif_file$decimalLongitude[idx[fill_long]] <- long2[fill_long]
    
  }
  
  # pass 6 - 0 to 0 coordinates
  gbif_file[is.na(decimalLatitude), decimalLatitude := 0.0]
  gbif_file[is.na(decimalLongitude), decimalLongitude := 0.0]
  
  # Merge herbaria locations
  gbif_file <- merge(gbif_file,
                     herbaria_location,
                     by = "institutionCode",
                     all.x = TRUE,
                     all.y = FALSE)
  
  gbif_file

}

# Coordinates already searched
if(file.exists("data/02-organized/HERBSHARE_metadata_locations.csv")) {
  coords_previous <- fread("data/02-organized/HERBSHARE_metadata_locations.csv")
  coords_previous <- coords_previous[, .(catalogNumber, institutionCode, gbifID, decimalLatitude, decimalLongitude)]
  coords_previous <- unique(coords_previous, by = c("catalogNumber", "institutionCode", "gbifID"))

  # Use previous coordinates if GBIF has none and the GBIF record is the same
  gbif_file[coords_previous,
            `:=`(decimalLatitude = fcoalesce(decimalLatitude, i.decimalLatitude),
                 decimalLongitude = fcoalesce(decimalLongitude, i.decimalLongitude)),
            on = c("catalogNumber", "institutionCode", "gbifID")]
}

# Get locations (only for specimens without coordinates)
gbif_file <- get_coords(gbif_file, herbaria_location)

# Order
setcolorder(gbif_file, c("rowID", setdiff(names(gbif_file), "rowID")))
gbif_file <- gbif_file[order(rowID)]

#Nestiosa
gbif_file[catalogNumber == 'barcode-01176923']$decimalLatitude <- -15.9672
gbif_file[catalogNumber == 'barcode-01176923']$decimalLongitude <- -5.7121
gbif_file[catalogNumber == 'barcode-01176923']$latitude <- -15.9672
gbif_file[catalogNumber == 'barcode-01176923']$longitude <- -5.7121

# Export file
fwrite(gbif_file, "data/02-organized/HERBSHARE_metadata_locations.csv")

#-------------------------------------------------------------------------------
#'@Compile-spectra

# Search of paths
file_paths <- list.files("data/01-spectra",
                         full.names = TRUE, 
                         recursive = TRUE,
                         pattern = "\\.(sed|sig|asd)$",)

# Read spectra
spectra <- read_spectra(paths = file_paths)

# Order columns
bands <- as.numeric(colnames(spectra)[-1])
bands <- bands[order(bands)]
spectra <- spectra[, .SD, .SDcols = c(colnames(spectra)[1], as.character(bands))]

# Export file
fwrite(spectra, "data/02-organized/spectra_compiled.csv")

# Files to use
database_names <- c(gbif_file$filename,
                    gbif_file$backgroundFilename[!is.na(gbif_file$backgroundFilename)],
                    gbif_file$whiteRefFilename[!is.na(gbif_file$whiteRefFilename)])

spectra_names <- spectra$filename

# Files that are not in spectra_names
setdiff(database_names, spectra_names)

# Files that are not in database_names
setdiff(spectra_names, database_names)





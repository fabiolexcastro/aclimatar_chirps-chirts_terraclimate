

## Load libraries -------------------------------------------------
require(pacman)
pacman::p_load(terra, R.utils, fs, sf, tidyverse, glue, gtools)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

## Function -------------------------------------------------------
list_web_links <- function(url, pattern = NULL, absolute = TRUE){
  
  # Load required packages
  require(rvest)
  require(stringr)
  require(xml2)
  
  # Read HTML
  pg <- read_html(url)
  
  # Extract href attributes
  lks <- pg |> html_nodes("a") |>html_attr("href") |>na.omit()
  
  # Optional filtering by pattern (regex)
  if (!is.null(pattern)) {lks <- lks[str_detect(lks, pattern)]}
  
  # Convert to absolute URLs if required
  if (absolute){lks <- url_absolute(lks, url)}
  
  return(lks)
}

# Vector ------------------------------------------------------------------
col0 <- geodata::gadm(country = 'COL', level = 0, path = './tmpr')

# CHIRPS ------------------------------------------------------------------

## Load data ------------------------------------------------------
dout <- './tif/chirps-v2_monthly'; dir_create(dout)
root <- 'https://data.chc.ucsb.edu/products/CHIRPS-2.0/global_monthly/tifs/'

# Links ------------------------------------------------------------
urls <- list_web_links(url = root)
urls <- urls[grepl(paste0("0.", paste(1995:2014, collapse = "|"), "."), urls)]

# To make the download ---------------------------------------------
trra <- map(.x = 1:length(urls), .f = function(i){
  
  ## Input + Output
  cat("URLE: ", basename(urle), '\n')
  urle <- urls[i]
  wrtn <- glue('{dout}/world_{basename(urle)}')

  ## To download
  download.file(url = urle, destfile = wrtn, mode = 'wb')
  gunzip(wrtn, destname = gsub('.gz', '', wrtn), overwrite = TRUE)
  
  ## To read
  rstr <- rast(gsub('.gz', '', wrtn))
  rstr <- terra::crop(rstr, col0)
  rstr <- terra::mask(rstr, col0)
  rstr <- terra::ifel(rstr == -9999, NA, rstr)
  
  ## Finish 
  return(rstr)
  
})
trra <- reduce(trra, c)
trra
terra::writeRaster(x = trra, filename = glue('./tif/chirps-v2_monthly/col_chirps_v-2.0.1995.01.01-2014.12.01.tif'), overwrite = TRUE)

# CHIRTS ------------------------------------------------------------------

## Links
dout <- './tif/chirts_monthly'; dir_create(dout)
root <- 'https://data.chc.ucsb.edu/products/CHIRTSmonthly/CHIRTSmax.CDR'
urls <- list_web_links(url = root)
urls <- paste0(dirname(urls), '/', basename(root), '/', basename(urls))

'https://data.chc.ucsb.edu/products/CHIRTSmonthly/CHIRTSmax.CDR/CHIRTSmax.1983.01.tif'
urls <- urls[grepl(paste0(".", paste(1995:2014, collapse = "|"), "."), urls)]
urls

# To make the download ---------------------------------------------
trra <- map(.x = 1:length(urls), .f = function(i){
  
  ## Input + Output
  cat("URLE: ", basename(urle[i]), '\n')
  urle <- urls[i]
  wrtn <- glue('{dout}/world_{basename(urle)}')
  
  ## To download
  download.file(url = urle, destfile = wrtn, mode = 'wb')
  
  ## To read
  rstr <- rast(wrtn)
  rstr <- terra::crop(rstr, col0)
  rstr <- terra::mask(rstr, col0)
  rstr <- terra::ifel(rstr == -9999, NA, rstr)
  
  ## Finish 
  return(rstr)
  
})

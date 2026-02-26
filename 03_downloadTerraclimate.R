
# Load libraries -------------------------------------------------------------------------
require(pacman)
p_load(terra, sf, fs, ggpubr, tidyverse, glue, dismo, geodata, gtools)

g <- gc(reset = T); rm(list = ls())
options(scipen = 999, warn = -1)

# Parameters --------------------------------------------------------------
root <- 'http://thredds.northwestknowledge.net:8080/thredds/fileServer/TERRACLIMATE_ALL/data'
vars <- c('tmax', 'tmin', 'ppt')
year <- 1995:2014
varb <- 'ppt'
col0 <- geodata::gadm(country = 'COL', level = 0, path = './tmpr')

# Function to download ----------------------------------------------------

## Function ---------------------------------
down.trra <- function(varb = 'ppt'){
  
  cat('To start: ', varb, '\n')
  
  ## Web URLs
  urls <- glue(
    '{root}/TerraClimate_{varb}_{1995:2014}.nc'
  ) %>% 
    as.character()
  
  ## To write the output file
  dout <- glue(
    './tif/terraclimate/raw/{basename(urls)}'
  ) %>% 
    as.character()
  
  ## To make the download
  make.down <- function(x, y){download.file(url = x, destfile = y, mode = 'wb')}
  map2(.x = urls, .y = dout, make.down)
  
  ## Finish
  cat('Done!\n')
  
}


## To apply the function --------------------
down.trra(varb = 'ppt')
down.trra(varb = 'tmin')
down.trra(varb = 'tmax')

# To list the results -----------------------------------------------------
done <- dir_ls('./tif/terraclimate/raw') %>% 
  as.character()

done <- tibble(name = basename(done),
               varb = str_sub(name, 14, 16), 
               year = str_sub(name, 18, nchar(name) - 3))

done %>% 
  group_by(varb) %>% 
  reframe(count = n())

# Extract by mask Colombia  -----------------------------------------------

##
fles <- dir_ls('./tif/terraclimate/raw') %>% as.character()

## 
rstr <- map(
  .x = 1:length(fles), 
  .f = function(i){
    cat('To process: ', i, '\n')
    rstr <- rast(fles[i])
    rstr <- terra::crop(rstr, col0)
    rstr <- terra::mask(rstr, col0)  
    return(rstr)
  }
)
rstr <- reduce(rstr, c)
rstr

##
prec <- rstr[[grep('ppt', names(rstr))]]
tmin <- rstr[[grep('tmin', names(rstr))]]
tmax <- rstr[[grep('tmax', names(rstr))]]

##
terra::writeRaster(x = prec, filename = './tif/terraclimate/col0/prec_year-month.tif')
terra::writeRaster(x = tmin, filename = './tif/terraclimate/col0/tmin_year-month.tif')
terra::writeRaster(x = tmax, filename = './tif/terraclimate/col0/tmax_year-month.tif')

# Monthly - Average -------------------------------------------------------

rstr <- map(.x = 1:12, .f = function(i){
  
  ## Select the layers 
  cat('Process:', month.abb[i], '\n')
  mnt <- ifelse(i < 10, paste0('0', i), as.character(i))
  ppt <- prec[[grep(paste0('-', mnt, '-'), time(prec))]]
  tmn <- tmin[[grep(paste0('-', mnt, '-'), time(tmin))]]
  tmx <- tmax[[grep(paste0('-', mnt, '-'), time(tmax))]]
  
  ## To calculate the average
  ppt <- mean(ppt)
  tmn <- mean(tmn)
  tmx <- mean(tmx)  
  
  ## To change the names 
  names(ppt) <- glue('prec_{i}')
  names(tmn) <- glue('tmin_{i}')
  names(tmx) <- glue('tmax_{i}')
  
  ## Finish! 
  return(c(ppt, tmn, tmx))
    
})

rstr <- reduce(rstr, c)
terra::writeRaster(rstr, filename = './tif/terraclimate/col0/prec-tmin-tmax_month.tif', overwrite = TRUE)




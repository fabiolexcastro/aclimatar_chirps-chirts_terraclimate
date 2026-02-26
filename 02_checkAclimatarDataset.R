

# Load libraries -------------------------------------------------------------------------
require(pacman)
p_load(terra, sf, fs, ggpubr, tidyverse, glue, dismo, geodata, gtools)

g <- gc(reset = T); rm(list = ls())
options(scipen = 999, warn = -1)

# Load data ---------------------------------------------------------------

## Colombia
col0 <- geodata::gadm(country = 'COL', level = 0, path = './tmpr')

## Aclimatar folder
fles.aclm <- dir_ls('//catalogue/aclimatar-world/aclimatar-w_v1/common_data/bioclimatic_variables/historical')
fles.aclm <- as.character(fles.aclm)

## CHIRPS + CHIRTmax folder [raw]
fles.chrp <- dir_ls('./tif/chirps-v2_monthly', regexp = '.tif$') %>% as.character()
fles.chrp <- grep('col', fles.chrp, value = T)

fles.chrt <- dir_ls('./tif/chirts_monthly') %>% as.character()

# Precipitation -----------------------------------------------------------

## Aclimatar
prec.aclm <- grep('prec', fles.aclm, value = T)
prec.aclm <- rast(prec.aclm)
prec.aclm <- terra::crop(prec.aclm, col0)
prec.aclm <- terra::mask(prec.aclm, col0)
prec.aclm <- terra::ifel(prec.aclm < 0, NA, prec.aclm)

dir.create('./tif/aclimatar')

## CHIRPS
prec.chrp <- rast(fles.chrp)

### Loop by each month
avrg <- map(.x = 1:12, .f = function(i){
  
  cat('To process: ', i, '\n')
  m <- ifelse(i < 10, paste0('0', i), as.character(i))
  
  ##
  r.c <- prec.chrp[[grep(paste0('.', m, '$'), names(prec.chrp), value = F)]]
  r.c <- mean(r.c)
  names(r.c) <- glue('prec-chirps_{i}')
  
  ##
  r.a <- prec.aclm[[grep(paste0('-', i, '$'), names(prec.aclm), value = F)]]
  r.a <- mean(r.a)
  names(r.a) <- glue('prec-aclimatar_{i}')
  
  ## 
  return(c(r.c, r.a))
  
})

avrg <- reduce(avrg, c)
names(avrg)

## Final average
chrp <- avrg[[grep('chirps', names(avrg))]]
aclm <- avrg[[grep('aclima', names(avrg))]]
chrp <- sum(chrp)
aclm <- sum(aclm)
prec <- c(chrp, aclm)
names(prec) <- c('CHIRPS', 'Aclimatar')

terra::writeRaster(x = aclm, filename = './tif/aclimatar/prec_sum.tif', overwrite = TRUE)

# Maximum temperature -----------------------------------------------------

## Maximum temperature
tmax.aclm <- rast(grep('tmax', fles.aclm, value = T))
tmax.chrt <- fles.chrt

tmax <- map(.x = 1:12, .f = function(i){
  
  ## Month
  cat('To process ', i, '\n')
  m <- ifelse(i < 10, paste0('0', i), i)
  
  ## Aclimatar + CHIRTS
  
  ### Aclimatar
  tmx.acl <- tmax.aclm[[grep(paste0('-', i, '$'), names(tmax.aclm), value = F)]]
  tmx.acl <- terra::crop(tmx.acl, col0)
  tmx.acl <- terra::mask(tmx.acl, col0)
  tmx.acl <- mean(tmx.acl)
  
  ### CHIRTS
  tmx.chr <- rast(grep(paste0('.', m, '.tif'), tmax.chrt, value = T))
  tmx.chr <- terra::crop(tmx.chr, col0)
  tmx.chr <- terra::mask(tmx.chr, col0)
  tmx.chr <- terra::ifel(tmx.chr == -9999, NA, tmx.chr)
  tmx.chr <- mean(tmx.chr)
  
  ## Average 
  tmx.acl <- mean(tmx.acl)
  tmx.chr <- mean(tmx.chr)
  
  ### To change the names
  names(tmx.acl) <- glue('tmax-aclm_{i}')
  names(tmx.chr) <- glue('tmax-chrt_{i}')
  
  ## Finish 
  return(c(tmx.acl, tmx.chr))
  
})

## Reduce stack
tmax <- reduce(tmax, c)

### Aclimatar
tmax.aclm <- tmax[[grep('aclm', names(tmax), value = F)]]
tmax.aclm <- mean(tmax.aclm)
terra::writeRaster(x = tmax.aclm, filename = './tif/aclimatar/tmax_avg.tif', overwrite = TRUE)

### CHIRTS
tmax.chrt <- tmax[[grep('chrt', names(tmax), value = F)]]
tmax.chrt <- mean(tmax.chrt)

tmax <- c(tmax.aclm, tmax.chrt)
names(tmax) <- c('tmax_aclimatar', 'tmax_chirts')

terra::writeRaster(x = tmax, filename = './bioc1_aclimatar-chirts_tmax.tif', overwrite = TRUE)

# To make the maps --------------------------------------------------------

## Precipitation ----------------------------------------------------------
prec.tble <- prec %>% terra::as.data.frame(xy = T) %>% as_tibble() %>% mutate(difr = Aclimatar - CHIRPS)
prec.tble <- prec.tble %>% gather(var, value, -c(x, y))

g.prec.vls <- ggplot() +
  geom_tile(data = prec.tble %>% filter(var != 'difr'), aes(x = x, y = y, fill = value)) + 
  scale_fill_viridis_c(direction = -1) +
  facet_wrap(.~var) +
  coord_sf() +
  labs(fill = 'Prec (mm)', x = 'Lon', y = 'Lat') +
  theme_bw() + 
  theme(
    legend.position = 'top', 
    legend.key.width = unit(3, 'line'), 
    legend.key.height = unit(0.5, 'line'),
    legend.title.position = 'top',
    legend.title = element_text(hjust = 0.5),
    axis.text = element_text(hjust = 0.5, size = 6)
  )

g.prec.dfr <-  ggplot() +
  geom_tile(data = prec.tble %>% filter(var == 'difr'), aes(x = x, y = y, fill = value)) + 
  scale_fill_viridis_c() +
  facet_wrap(.~var) +
  coord_sf() +
  labs(fill = 'Prec (mm)', x = 'Lon', y = 'Lat') +
  theme_bw() + 
  theme(
    legend.position = 'right', 
    legend.key.width = unit(0.3, 'line'), 
    legend.key.height = unit(3, 'line'),
    legend.title.position = 'top',
    legend.title = element_text(hjust = 0.5),
    axis.text = element_text(hjust = 0.5, size = 6)
  )

gg.prec <- ggpubr::ggarrange(g.prec.vls, g.prec.dfr, ncol = 2, nrow = 1)

ggsave(plot = gg.prec, filename = './png/maps/prec_values-dfrn.jpg', units = 'in', width = 10, height = 6, dpi = 300, create.dir = T)

## Maximum temperature -------------------------------------------------------------
names(tmax) <- c('x', 'y', 'Aclimatar', 'CHIRTS')
tmax <- terra::as.data.frame(tmax, xy = T) %>% as_tibble() %>% mutate(difr = Aclimatar - CHIRTS)
tmax <- tmax %>% gather(var, value, -c(x, y))
hist(tmax$difr)

g.tasm.vls <- ggplot() +
  geom_tile(data = tmax %>% filter(var != 'difr'), aes(x = x, y = y, fill = value)) + 
  scale_fill_viridis_c() +
  facet_wrap(.~var) +
  coord_sf() +
  labs(fill = 'Tmax (°C)', x = 'Lon', y = 'Lat') +
  theme_bw() + 
  theme(
    legend.position = 'top', 
    legend.key.width = unit(3, 'line'), 
    legend.key.height = unit(0.5, 'line'),
    legend.title.position = 'top',
    legend.title = element_text(hjust = 0.5),
    axis.text = element_text(hjust = 0.5, size = 6)
  )

g.tasm.vls

g.tasm.dfr <- ggplot() +
  geom_tile(data = tmax %>% filter(var == 'difr'), aes(x = x, y = y, fill = value)) + 
  scale_fill_viridis_c() +
  facet_wrap(.~var) +
  coord_sf() +
  labs(fill = 'Tmax (°C)', x = 'Lon', y = 'Lat') +
  theme_bw() + 
  theme(
    legend.position = 'right', 
    legend.key.width = unit(0.3, 'line'), 
    legend.key.height = unit(3, 'line'),
    legend.title.position = 'top',
    legend.title = element_text(hjust = 0.5),
    axis.text = element_text(hjust = 0.5, size = 6)
  )

g.tasm.dfr

gg.tasm <- ggpubr::ggarrange(g.tasm.vls, g.tasm.dfr, ncol = 2, nrow = 1)
gg.tasm

ggsave(plot = gg.tasm, filename = './png/maps/tmax_values-dfrn.jpg', units = 'in', width = 10, height = 6, dpi = 300, create.dir = T)

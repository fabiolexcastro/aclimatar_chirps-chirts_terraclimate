

# Load libraries -------------------------------------------------------------------------
require(pacman)
p_load(terra, sf, fs, ggpubr, RColorBrewer, classInt, tidyverse, glue, dismo, geodata, gtools)

g <- gc(reset = T); rm(list = ls())
options(scipen = 999, warn = -1)

# Load data -------------------------------------------------------------------------------

##
vars <- c('tmax', 'prec')

##
trra <- terra::rast('./tif/terraclimate/col0/prec-tmin-tmax_month.tif')
aclm <- c(terra::rast('./tif/aclimatar/prec_sum.tif'),
          terra::rast('./tif/aclimatar/tmax_avg.tif'))

##
names(aclm) <- c('Aclimatar_Prec', 'Aclimatar_Tmax')

## 
col1 <- st_as_sf(geodata::gadm(country = 'COL', level = 1, path = './tmpr'))

# Average Terraclimate ----------------------------------------------------
trra <- map(.x = vars, .f = function(v){
  cat('To process: ', v, '\n')  
  varb <- v
  rstr <- trra[[grep(varb, names(trra))]]
  if(varb == 'tmax'){
    fnal <- mean(rstr)
  } else {
    fnal <- sum(rstr)
  }
  names(fnal) <- varb
  return(fnal)
})
trra <- reduce(trra, c)
names(trra) <- c('Terraclimate')

# To make the stack  ------------------------------------------------------

## Resampling 
trra <- terra::resample(trra, aclm, method = 'bilinear')
names(trra) <- c('Terraclimate_Tmax', 'Terraclimate_Prec')

## Stacking 
stck <- c(trra, aclm)

## Raster to table
tble <- terra::as.data.frame(stck, xy = T) %>% as_tibble()
tble <- tble %>% gather(var, value, -c(x, y))
tble <- tble %>% separate(col = 'var', into = c('Source', 'Variable'), sep = '_')
tble <- tble %>% spread(Variable, value)

# To make the plot --------------------------------------------------------

## Function for making the map
varb <- 'Tmax'
clrs <- brewer.pal(n = 9, name = 'YlOrRd')
unit <- 'Tmax'


## The function was run manually
make.map <- function(varb, clrs, unit){
  
  ##
  cat('To start the analysis!\n')
  tbl <- tble %>% 
    dplyr::select(x, y, Source, varb) %>% 
    # spread(Source, Prec) %>% 
    spread(Source, Tmax) %>% 
    mutate(
      difr = Terraclimate - Aclimatar
    )
  
  if(varb == 'Prec'){
    print(varb)
    tbl <- tbl %>% 
      mutate(difr = (difr / Aclimatar) * 100)
    thr <- quantile(tbl$difr, 0.99, na.rm = T)
    tbl <- tbl %>% 
      mutate(difr = ifelse(difr > thr, thr, difr))
  }
  
  raw <- tbl %>% 
    dplyr::select(-difr) %>% 
    gather(var, value, -c(x, y))
  
  dfr <- tbl %>% 
    dplyr::select(-Aclimatar, -Terraclimate) %>% 
    mutate(var = 'difr')
  
  ## By percentiles classification 
  if(varb == 'Tmax'){
    
    dfr <- dfr %>% 
      mutate(
        difr_class = case_when(
          difr <  -5               ~  "< -5",
          difr >= -5 & difr < -0.5 ~   "-5 to -0.5",
          difr >= -0.5 & difr <= 0.5 ~ "-0.5 to 0.5",
          difr >   0.5 & difr <= 5   ~ "0.5 to 5",
          difr >   5               ~ "> 5"
        )
      )
    
    dfr <- dfr %>% 
      mutate(
        difr_class = factor(difr_class, 
                            levels = c('< -5', '-5 to -0.5', '-0.5 to 0.5', '0.5 to 5', '> 5'))
      )
    
    ## To make the map
    g.dfr <- ggplot() +
      geom_tile(data = dfr, aes(x = x, y = y, fill = difr_class)) + 
      scale_fill_manual(values = rev(RColorBrewer::brewer.pal(n = 5, name = 'RdYlBu'))) +
      facet_wrap(.~var) +
      coord_sf() +
      labs(fill = unit, x = 'Lon', y = 'Lat') +
      theme_bw() + 
      theme(
        legend.position = 'top', 
        # legend.key.width = unit(0.3, 'line'), 
        # legend.key.height = unit(3, 'line'),
        legend.title.position = 'top',
        legend.title = element_text(hjust = 0.5),
        axis.text = element_text(hjust = 0.5, size = 6)
      )
    
    g.dfr
    
  }
  
  ##
  g.vls <- ggplot() + 
    geom_tile(data = raw, aes(x = x, y = y, fill = value)) +
    facet_wrap(.~var) +
    scale_fill_gradientn(colors = clrs) +
    geom_sf(data = col1, fill = NA, col = 'grey30') + 
    coord_sf() +
    labs(fill = unit, x = 'Lon', y = 'Lat') + 
    theme_bw() +
    theme(
      legend.position = 'top', 
      legend.key.width = unit(3, 'line'), 
      legend.key.height = unit(0.5, 'line'),
      legend.title.position = 'top',
      legend.title = element_text(hjust = 0.5),
      axis.text = element_text(hjust = 0.5, size = 6)
    )
  
  ##
  if(varb == 'Prec'){
    g.dfr <- ggplot() +
      geom_tile(data = dfr, aes(x = x, y = y, fill = difr)) + 
      scale_fill_gradientn(colors = clrs) +
      facet_wrap(.~var) +
      coord_sf() +
      labs(fill = unit, x = 'Lon', y = 'Lat') +
      theme_bw() + 
      theme(
        legend.position = 'right', 
        legend.key.width = unit(0.3, 'line'), 
        legend.key.height = unit(3, 'line'),
        legend.title.position = 'top',
        legend.title = element_text(hjust = 0.5),
        axis.text = element_text(hjust = 0.5, size = 6)
      )
  }
  
  
  ## 
  g.all <- ggpubr::ggarrange(g.vls, g.dfr, nrow = 1, ncol = 2)
  ggsave(plot =g.all, filename = glue('./png/maps/{varb}_values-dfrn_terraclimate.jpg'), unit = 'in', width = 10, height = 6, dpi = 300, create.dir = T)
  cat('Done!\n')
  
  
}















# This script calculates the changed pixel frequencies for each analysis polygon
# as well as produces Fig 1 and 2 of the study with area-weighted mean fractions of changed pixels in each environmental group

#### Packages ----

library(sf)
library(terra)
library(exactextractr)
library(dplyr)
library(tidyr)
library(lubridate)



#### Polygon data ----

grupa1 <- read_sf("./poligoni_atlasiti/00_grupa1.gpkg")
grupa2 <- read_sf("./poligoni_atlasiti/00_grupa2.gpkg")
grupa3 <- read_sf("./poligoni_atlasiti/00_grupa3.gpkg")
grupa4 <- read_sf("./poligoni_atlasiti/00_grupa4.gpkg")


# defining periods
periodi <- c(
  "aprmay",
  "aprjun",
  "aprjul",
  "apraug",
  "mayjun",
  "mayjul",
  "mayaug",
  "junjul",
  "junaug",
  "julaug"
)



#### Calculations, group 1 - 3 (adjacent years) ----

# compiling stacks of analysis years for different seasonal periods
for(periods in periodi) {
  
  message("Period: ", periods)
  
  faili <- list.files("../GEE/DW_layers",pattern = paste0(periods,".tif$"), full.names = TRUE)
  
  parmainas <- vector("list", length(faili)- 1)
  
  for(i in 2:length(faili)) {
    print(i)
    pirmais <- terra::rast(faili[[i-1]])
    otrais <- terra::rast(faili[[i]])
    parmainas[[i - 1]] <- terra::ifel(pirmais == otrais, 0, 1)
  }
  
  parmainas_stack <- rast(parmainas)
  names(parmainas_stack) <- paste0(16:23,"_",17:24)
  
  writeRaster(parmainas_stack,paste0("../GEE/DW_binary_change/stacks/",periods,"_change_stack.tif"))
} 

# all stacks 
faili2 <- list.files("../GEE/DW_binary_change/stacks/",full.names = TRUE)


#only groups 1 -3, because group 4 needs years 1 -3 compared
grupas <- c("grupa1","grupa2","grupa3") 


# calculations as a cycle, the years needed will be selected later

for(grupa in grupas) {
  
  pol <- get(grupa)
  pol$area <- as.numeric(st_area(pol)) # area
  pol$perimeter <- as.numeric(
    st_length(st_boundary(pol))) # perimeter
  
  rez_final <- pol
  
  for (fails in faili2) {
    
    r <- terra::rast(fails)
    rez <- exactextractr::exact_extract(
      r,
      pol,
      fun = "frac"
    )
    rez2 <- rez %>%
      dplyr::select(starts_with("frac_1"))
    
    period <- tools::file_path_sans_ext(basename(fails))
    period <- sub("_change_stack$", "", period)
    
    names(rez2) <- paste0(
      period, "_", names(rez2)
    )
    
    rez_final <- bind_cols(
      rez_final,
      rez2
    )
  }
  
  write_parquet(
    st_drop_geometry(rez_final),
    paste0(
      "../Results/Binary_change_results/",
      grupa,
      "_change_frac.parquet"
    )
  )
}



#### Calculations, group 4 (years 1-3) ----

# binary raster stacks for years 1-3

for(periods in periodi) {
  
  message("Period: ", periods)
  
  faili <- sort(list.files("../Geodati/DW/DW_mosaic",pattern = paste0(periods,".tif$"), full.names = TRUE))
  
  parmainas <- vector("list", length(faili)- 2)
  
  for(i in 3:length(faili)) {
    print(i)
    pirmais <- terra::rast(faili[[i-2]])
    otrais <- terra::rast(faili[[i]])
    parmainas[[i - 2]] <- terra::ifel(pirmais == otrais, 0, 1)
  }
  
  parmainas_stack <- rast(parmainas)
  names(parmainas_stack) <- paste0(16:22,"_",18:24)
  
  writeRaster(parmainas_stack,paste0("../Geodati/DW/DW_change/",periods,"3yr_change_stack.tif"))
}



faili3yr <- list.files("../Geodati/DW/DW_change/",
                       pattern = "3yr_change_stack\\.tif$",full.names = TRUE)


rez_final <- grupa4


# calculations in a cycle
for (fails in faili3yr) {
  
  r <- terra::rast(fails)
  rez <- exactextractr::exact_extract(
    r,
    grupa4,
    fun = "frac"
  )
  rez2 <- rez %>%
    dplyr::select(starts_with("frac_1"))
  
  period <- tools::file_path_sans_ext(basename(fails))
  period <- sub("3yr_change_stack$", "", period)
  
  names(rez2) <- paste0(
    period, "_", names(rez2)
  )
  
  rez_final <- bind_cols(
    rez_final,
    rez2
  )
}

write_parquet(
  st_drop_geometry(rez_final),
  "./Results/Binary_change_results/grupa4_3yr_change_frac.parquet"
)























# defining seasonal periods
periodi <- c(
  "aprmay",
  "aprjun",
  "aprjul",
  "apraug",
  "mayjun",
  "mayjul",
  "mayaug",
  "junjul",
  "junaug",
  "julaug"
)

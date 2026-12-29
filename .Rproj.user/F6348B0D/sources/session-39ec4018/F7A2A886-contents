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




#### Weighted average change calculations ----
# For change fraction figures


##### Group 1 ----
# weighted average of all analysis years

grupa1 <- read_parquet("./rezultati_binari_parmainas/grupa1_change_frac.parquet")

grupa1_parmainas <- grupa1 %>%
  select(grupa,ID,area,perimeter)

for (period in periodi) {
  
  cols <- grep(
    paste0("^", period, "_frac_1"),
    names(grupa1),
    value = TRUE
  )
  
  grupa1_parmainas[[period]] <- rowMeans(
    grupa1[, cols],
    na.rm = TRUE
  )
}


##### Group 2 ----
# change fraction whne comparing year before and after change

grupa2 <- read_parquet("./rezultati_binari_parmainas/grupa2_change_frac.parquet")

grupa2_parmainas <- grupa2 %>%
  select(gads1,gads2,kods,grupa,ID,area,perimeter)

grupa2$gads2 <- as.numeric(grupa2$gads2)

for (period in periodi) {
  
  grupa2_parmainas[[period]] <- NA_real_
  
  for (i in seq_len(nrow(grupa2))) {
    
    gads2 <- grupa2$gads2[i]
    
    year_from <- sprintf("%02d", (gads2 - 1) %% 100)
    year_to   <- sprintf("%02d", gads2 %% 100)
    
    col_name <- paste0(
      period,
      "_frac_1.",
      year_from,
      "_",
      year_to
    )
    
    if (col_name %in% names(grupa2)) {
      grupa2_parmainas[[paste0(period)]][i] <- grupa2[[col_name]][i]
    }
  }
}


##### Group 3 ----
# Weighted average change fractions from observation year and all years before

grupa3 <- read_parquet("./rezultati_binari_parmainas/grupa3_change_frac.parquet")

grupa3_parmainas <- grupa3 %>%
  select(CODE_EC,NAME_EC,VARIANT_EC,OBS_DATE,gads,grupa,ID,perimeter,area)

for (period in periodi) {
  
  cols <- grep(
    paste0("^", period, "_frac_1"),
    names(grupa3),
    value = TRUE
  )
  
  grupa3_parmainas[[period]] <- sapply(seq_len(nrow(grupa3)), function(i) {
    
    gads <- grupa3$gads[i]
    
    years <- 2016:(gads)
    
    year_cols <- paste0(
      period, "_frac_1.",
      sprintf("%02d", years %% 100),
      "_",
      sprintf("%02d", (years + 1) %% 100)
    )
    
    year_cols <- year_cols[year_cols %in% cols]
    
    mean(
      as.numeric(grupa3[i, year_cols]),
      na.rm = TRUE
    )
  })
}


##### Group 4 ----
# change fraction when comparing year before and after change (years 1 - 3)
grupa4 <- read_parquet("./rezultati_binari_parmainas/grupa4_3yr_change_frac.parquet")

grupa4_parmainas <- grupa4 %>%
  select(vgr,p_cirp,gads,gk,skujkoki,lapkoki,grupa,ID,area,perimeter)

grupa4$gads <- as.numeric(grupa4$gads)

for (period in periodi) {
  
  grupa4[[paste0(period)]] <- NA_real_
  
  for (i in seq_len(nrow(grupa4))) {
    
    gads <- grupa4$gads[i]
    
    year_from <- sprintf("%02d", (gads - 1) %% 100)
    year_to   <- sprintf("%02d", (gads + 1) %% 100)
    
    col_name <- paste0(
      period,
      "_frac_1.",
      year_from,
      "_",
      year_to
    )
    
    if (col_name %in% names(grupa4)) {
      grupa4_parmainas[[paste0(period)]][i] <- grupa4[[col_name]][i]
    }
  }
}


# joining groups
unchanged_groups <- bind_rows(grupa1_parmainas,grupa3_parmainas)
changed_groups <- bind_rows(grupa2_parmainas,grupa4_parmainas)










# This script selects the polygons in each environmental group 
# The last part of the script compiles the groups into more convenient format for further analysis
# the numbering of environmental groups in this script corresponds to the group numbers presented in Table 1 of the manuscript


#### PACKAGES ####

library(sf)
library(dplyr)
library(sfarrow)



######## DATA ############

# Agricultural data in Latvia
# Downloaded from:
# https://data.gov.lv/dati/lv/dataset?q=lauku+atbalsta+dienests
# A separate layer for each year - "Lauku atbalsta dienesta Lauku reģistra dati par xxxx. gadu"

lauki24 <- read_sf("../Dati/lauki_2024.gpkg")
lauki23 <- read_sf("../Dati/lauki_2023.gpkg")
lauki22 <- read_sf("../Dati/lauki_2022.gpkg")
lauki21 <- read_sf("../Dati/lauki_2021.gpkg")
lauki20 <- read_sf("../Dati/lauki_2020.gpkg")
lauki19 <- read_sf("../Dati/lauki_2019.gpkg")
lauki18 <- read_sf("../Dati/lauki_2018.gpkg")
lauki17 <- read_sf("../Dati/lauki_2017.gpkg")
lauki16 <- read_sf("../Dati/lauki_2016.gpkg")

# EU habitats data in Latvia
# Downloaded from:
# https://data.gov.lv/dati/dataset/aizsargajamas-dzivotnes-biotopi
biotopi <- read_sf("../Geodati/Ozols_biotopi.gpkg")

# Forest data
# Received from State Forest Register on 07.01.2024
mvr24 <- st_read_parquet("../Geodati/MVR_2024/nogabali_2024janv.parquet")




#### Agricultural polygons  #####

# below, thedivision into three groups is specified - spring crops, winter crops and cultivated grasslands
# In the database, crop type is specified by a three number code


# SPRING CROPS (vasarāji):

# kvieši,vasaras (111) 
# kvieši, vasaras, ar stiebrzāļu pasēju vai tauriņziežu pasēju (113)
# speltas kvieši, vasaras (115)
# speltas kvieši, vasaras, ar stiebrzāļu pasēju vai tauriņziežu pasēju (118)
# mieži, vasaras (131)
# mieži, vasaras, ar stiebrzāļu vai tauriņziežu pasēju (133)
# auzas (140)
# auzas ar stiebrzāļu vai tauriņziežu pasēju (141)
# tritikāle, vasaras (150)
# tritikāle, vasaras, ar stiebrzāļu vai tauriņziežu pasēju (152)
# griķi (160)
# griķi ar tauriņziežu pasēju (161)

vasaraji <- c(111,113,115,118,131,133,140,141,150,152,160,161)


# WINTER CROPS (ziemāji)

# kvieši, ziemas (112)
# speltas kvieši, ziemas (116)
# kvieši, ziemas, ar stiebrzāļu pasēju vai tauriņziežu pasēju (117)
# speltas kvieši, ziemas, ar stiebrzāļu pasēju vai tauriņziežu pasēju (119)
# rudzi (121)
# rudzi, "Kaupo" šķirnes (122)
# rudzu populācijas, izņemot "Kaupo" šķirnes (123)
# rudzi ar stiebrzāļu pasēju vai tauriņziežu pasēju (124)
# rudzi, populācijas šķirnes, t. sk. ‘Kaupo’, ar stiebrzāļu pasēju vai tauriņziežu pasēju (125)
# mieži, ziemas (132)
# mieži, ziemas, ar stiebrzāļu pasēju vai tauriņziežu pasēju (135)
# tritikāle, ziemas (151)
# tritikāle, ziemas, ar stiebrzāļu pasēju vai tauriņziežu pasēju (154)

ziemaji <- c(112,116,117,119,121,122,123,124,125,132,135,151,154)


# CULTIVATED GRASSLANDS (kultivētie zālāji)

# Lini, šķiedras (310)
# Lini, eļļas (330)
# Vīki, vasaras (441)
# Vīķi, ziemas (442)
# Vīķi, vasaras, sēklas ieguvei (471)
# Vīķi, ziemas, sēklas ieguvei (472)
# Miežabrālis (641)
# Citur neminētas stiebrzāles (713)
# Esparsete (714)
# Aramzemē sētu stiebrzāļu vai lopbarības zālaugu (arī proteīnaugu) maisījums (720)
# Sarkanais āboliņš (723)
# Baltais āboliņš (724)
# Bastarda āboliņš (725)
# Lucerna (726)
# Austrumu galega (727)
# Ragainais vanagnadziņš (728)
# Amoliņš (729)
# Pļavas timotiņš sēklas ieguvei (731)
# Pļavas auzene sēklas ieguvei (732)
# Hibrīdā airene sēklas ieguvei (733)
# Daudzziedu viengadīgā airene sēklas ieguvei (734)
# Sarkanā auzene sēklas ieguvei (735)
# Ganību airene sēklas ieguvei (736)
# Niedru auzene sēklas ieguvei (737)
# Pļavas skarene sēklas ieguvei (738)
# Kamolzāle sēklas ieguvei (739)
# Aramzemē sētu stiebrzāļu un tauriņziežu maisījums, kurā tauriņzieži > 50 % (760)
# Auzeņairene sēklas ieguvei (761)
# Sarkanais āboliņš sēklas ieguvei (773)
# Baltais āboliņš sēklas ieguvei (774)
# Bastarda āboliņš sēklas ieguvei (775)
# Lucerna sēklas ieguvei (776)
# Austrumu galega sēklas ieguvei (777)
# Ragainais vanagnadziņš sēklas ieguvei (778)
# Amoliņš sēklas ieguvei (779)
# Inkarnāta āboliņš (781)
# Esparsete sēklas ieguvei (784)
# Ķimene (878)
# Citi kultivēti nektāraugi (ežziede, biškrēsliņš, pūķgalve, melisa 
# (citronmētra, citronmelisa), daglītis, dedestiņa, kaķumētra, rudzupuķe) (930)
# Nektāraugi savstarpējos maisījumos vai citur neminētie nektāraugi 
# (t. sk. zilā kāpnīte, malva, izops, mātere, gurķumētra, salvija, citronmētra, tauksakne, raudene) (940)

kultivetie <- c(310,330,441,442,471,472,641,713,714,720,723,724,725,726,727,728,729,
                731,732,733,734,735,736,737,738,739,760,761,773,774,775,776,777,778,779,781,784,878,930,940)




###### 11 - spring crops (vasarāji) ----
# Selection criteria:
# 1) In all analysis years (16-24), spring crops are grown (as defined above)
# 2) The polygon is at least 1000 m2 (to avoid small and odd (e.g., very narrow and long) shapes 
# that could be introduced by selecting overlapping polygons in different databases)

lauki24_vasaraji <- lauki24 %>%
  filter(PRODUCT_CODE %in% vasaraji)
lauki23_vasaraji <- lauki23 %>%
  filter(PRODUCT_CODE %in% vasaraji)
lauki22_vasaraji <- lauki22 %>%
  filter(PRODUCT_CODE %in% vasaraji)
lauki21_vasaraji <- lauki21 %>%
  filter(PRODUCT_CODE %in% vasaraji)
lauki20_vasaraji <- lauki20 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS %in% vasaraji)
lauki19_vasaraji <- lauki19 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS %in% vasaraji)
lauki18_vasaraji <- lauki18 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS %in% vasaraji)
lauki17_vasaraji <- lauki17 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS %in% vasaraji)
lauki16_vasaraji <- lauki16 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS %in% vasaraji)

lauki23_24_vasaraji <- st_intersection(lauki24_vasaraji,lauki23_vasaraji) # overlaps
lauki22_24_vasaraji <- st_intersection(lauki23_24_vasaraji,lauki22_vasaraji) # overlaps
lauki21_24_vasaraji <- st_intersection(lauki22_24_vasaraji,lauki21_vasaraji) # overlaps
lauki20_24_vasaraji <- st_intersection(lauki21_24_vasaraji,lauki20_vasaraji) # overlaps
lauki19_24_vasaraji <- st_intersection(lauki20_24_vasaraji,lauki19_vasaraji) # overlaps
lauki18_24_vasaraji <- st_intersection(lauki19_24_vasaraji,lauki18_vasaraji) # overlaps
lauki17_24_vasaraji <- st_intersection(lauki18_24_vasaraji,lauki17_vasaraji) # overlaps
lauki16_24_vasaraji <- st_intersection(lauki17_24_vasaraji,lauki16_vasaraji) # overlaps, 14150

lauki16_24_vasaraji <- st_collection_extract(lauki16_24_vasaraji, "POLYGON") # to remove points and lines, 7539
lauki16_24_vasaraji <- st_cast(lauki16_24_vasaraji, "POLYGON")  
# for multipolygons to be divided into individual polygons, 8305

lauki16_24_vasaraji$platiba <- st_area(lauki16_24_vasaraji)
lauki16_24_vasaraji_f <- lauki16_24_vasaraji %>%
  filter(as.numeric(platiba) >= 1000) # 2254

summary(lauki16_24_vasaraji_f$platiba) 

# selection of a random 999 polygon subset
set.seed(1);lauki16_24_vasaraji_poligoni <- lauki16_24_vasaraji_f %>% sample_n(999)

st_write(lauki16_24_vasaraji_poligoni, "./Selected_polygons/11_LIZ_vasaraji.gpkg")

rm(lauki23_24_vasaraji,lauki22_24_vasaraji,lauki21_24_vasaraji,lauki20_24_vasaraji,lauki19_24_vasaraji,
   lauki18_24_vasaraji,lauki17_24_vasaraji,lauki16_24_vasaraji,lauki16_24_vasaraji_f,lauki16_24_vasaraji_poligoni)



###### 12 - winter crops (ziemāji) ----
# Selection criteria:
# 1) In all analysis years (16-24), winter crops are grown (as defined above)
# 2) The polygon is at least 1000 m2 (to avoid small and odd (e.g., very narrow and long) shapes 
# that could be introduced by selecting overlapping polygons in different databases)

lauki24_ziemaji <- lauki24 %>%
  filter(PRODUCT_CODE %in% ziemaji)
lauki23_ziemaji <- lauki23 %>%
  filter(PRODUCT_CODE %in% ziemaji)
lauki22_ziemaji <- lauki22 %>%
  filter(PRODUCT_CODE %in% ziemaji)
lauki21_ziemaji <- lauki21 %>%
  filter(PRODUCT_CODE %in% ziemaji)
lauki20_ziemaji <- lauki20 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS %in% ziemaji)
lauki19_ziemaji <- lauki19 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS %in% ziemaji)
lauki18_ziemaji <- lauki18 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS %in% ziemaji)
lauki17_ziemaji <- lauki17 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS %in% ziemaji)
lauki16_ziemaji <- lauki16 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS %in% ziemaji)

lauki23_24_ziemaji <- st_intersection(lauki24_ziemaji,lauki23_ziemaji) # overlaps
lauki22_24_ziemaji <- st_intersection(lauki23_24_ziemaji,lauki22_ziemaji) # overlaps
lauki21_24_ziemaji <- st_intersection(lauki22_24_ziemaji,lauki21_ziemaji) # overlaps
lauki20_24_ziemaji <- st_intersection(lauki21_24_ziemaji,lauki20_ziemaji) # overlaps
lauki19_24_ziemaji <- st_intersection(lauki20_24_ziemaji,lauki19_ziemaji) # overlaps
lauki18_24_ziemaji <- st_intersection(lauki19_24_ziemaji,lauki18_ziemaji) # overlaps
lauki17_24_ziemaji <- st_intersection(lauki18_24_ziemaji,lauki17_ziemaji) # overlaps
lauki16_24_ziemaji <- st_intersection(lauki17_24_ziemaji,lauki16_ziemaji) # overlaps, 2254

lauki16_24_ziemaji <- st_collection_extract(lauki16_24_ziemaji, "POLYGON") # to remove points and lines, 2777
lauki16_24_ziemaji <- st_cast(lauki16_24_ziemaji, "POLYGON")  
# for multipolygons to be divided into individual polygons, 2973 objekti

lauki16_24_ziemaji$platiba <- st_area(lauki16_24_ziemaji)
lauki16_24_ziemaji_f <- lauki16_24_ziemaji %>%
  filter(as.numeric(platiba) >= 1000) # 176 

summary(lauki16_24_ziemaji_f$platiba) 

st_write(lauki16_24_ziemaji_f, "./Selected_polygons/12_LIZ_ziemaji.gpkg")

rm(lauki23_24_ziemaji,lauki22_24_ziemaji,lauki21_24_ziemaji,lauki20_24_ziemaji,lauki19_24_ziemaji,
   lauki18_24_ziemaji,lauki17_24_ziemaji,lauki16_24_ziemaji,lauki16_24_ziemaji_f)



###### 13 - cultivated grasslands (kultivētie zālāji) ----
# Selection criteria:
# 1) In all analysis years (16-24), cultivated grasslands are grown (as defined above)
# 2) The polygon is at least 1000 m2 (to avoid small and odd (e.g., very narrow and long) shapes 
# that could be introduced by selecting overlapping polygons in different databases)

lauki24_kultivetie <- lauki24 %>%
  filter(PRODUCT_CODE %in% kultivetie)
lauki23_kultivetie <- lauki23 %>%
  filter(PRODUCT_CODE %in% kultivetie)
lauki22_kultivetie <- lauki22 %>%
  filter(PRODUCT_CODE %in% kultivetie)
lauki21_kultivetie <- lauki21 %>%
  filter(PRODUCT_CODE %in% kultivetie)
lauki20_kultivetie <- lauki20 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS %in% kultivetie)
lauki19_kultivetie <- lauki19 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS %in% kultivetie)
lauki18_kultivetie <- lauki18 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS %in% kultivetie)
lauki17_kultivetie <- lauki17 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS %in% kultivetie)
lauki16_kultivetie <- lauki16 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS %in% kultivetie)

lauki23_24_kultivetie <- st_intersection(lauki24_kultivetie,lauki23_kultivetie) # overlaps
lauki22_24_kultivetie <- st_intersection(lauki23_24_kultivetie,lauki22_kultivetie) # overlaps
lauki21_24_kultivetie <- st_intersection(lauki22_24_kultivetie,lauki21_kultivetie) # overlaps
lauki20_24_kultivetie <- st_intersection(lauki21_24_kultivetie,lauki20_kultivetie) # overlaps
lauki19_24_kultivetie <- st_intersection(lauki20_24_kultivetie,lauki19_kultivetie) # overlaps
lauki18_24_kultivetie <- st_intersection(lauki19_24_kultivetie,lauki18_kultivetie) # overlaps
lauki17_24_kultivetie <- st_intersection(lauki18_24_kultivetie,lauki17_kultivetie) # overlaps
lauki16_24_kultivetie <- st_intersection(lauki17_24_kultivetie,lauki16_kultivetie) # overlaps, 73046

lauki16_24_kultivetie <- st_collection_extract(lauki16_24_kultivetie, "POLYGON") # to remove points and line, 8734
lauki16_24_kultivetie <- st_cast(lauki16_24_kultivetie, "POLYGON")  
# for multipolygons to be divided into individual polygons, 9900 objekti

lauki16_24_kultivetie$platiba <- st_area(lauki16_24_kultivetie)
lauki16_24_kultivetie_f <- lauki16_24_kultivetie %>%
  filter(as.numeric(platiba) >= 1000) # 1140 

summary(lauki16_24_kultivetie_f$platiba) 

# selection of a random 999 polygon subset
set.seed(1);lauki16_24_kultivetie_poligoni <- lauki16_24_kultivetie_f %>% sample_n(999)

st_write(lauki16_24_kultivetie_poligoni, "./Selected_polygons/13_LIZ_kultivetie_zalaji.gpkg")

rm(lauki23_24_kultivetie,lauki22_24_kultivetie,lauki21_24_kultivetie,lauki20_24_kultivetie,lauki19_24_kultivetie,
   lauki18_24_kultivetie,lauki17_24_kultivetie,lauki16_24_kultivetie,lauki16_24_kultivetie_f,lauki16_24_kultivetie_poligoni)



###### 14 - permanent grassland to spring crops (ilggadīgais zālājs - vasarāji) ----
# Selection criteria:
# 1) Between any two adjacent years there is a change of permanent grasslands (code 710) to spring crops (as defined above)
# 2) The polygon is at least 1000 m2 (to avoid small and odd (e.g., very narrow and long) shapes 
# that could be introduced by selecting overlapping polygons in different databases)

# Layers with pernament grasslands are needed for each year
lauki23_zalaji <- lauki23 %>%
  filter(PRODUCT_CODE == "710")
lauki22_zalaji <- lauki22 %>%
  filter(PRODUCT_CODE == "710")
lauki21_zalaji <- lauki21 %>%
  filter(PRODUCT_CODE == "710")
lauki20_zalaji <- lauki20 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS == "710")
lauki19_zalaji <- lauki19 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS == "710")
lauki18_zalaji <- lauki18 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS == "710")
lauki17_zalaji <- lauki17 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS == "710")
lauki16_zalaji <- lauki16 %>%
  filter(PIETEIKTAIS_KULTURAS_KODS == "710")


# overlap between adjacent years

zalaji16_vasaraji17 <- st_intersection(lauki16_zalaji,lauki17_vasaraji) 
zalaji16_vasaraji17 <- st_collection_extract(zalaji16_vasaraji17, "POLYGON")
zalaji16_vasaraji17 <- st_cast(zalaji16_vasaraji17, "POLYGON")  # 28407
zalaji16_vasaraji17$platiba <- st_area(zalaji16_vasaraji17)
zalaji16_vasaraji17 <- zalaji16_vasaraji17 %>%
  filter(as.numeric(platiba) >= 1000) # 7380
zalaji16_vasaraji17 <- zalaji16_vasaraji17 %>%
  rename(gads1 = PIETEIKUMA_GADS,
         gads2 = PIETEIKUMA_GADS.1,
         kods = PIETEIKTAIS_KULTURAS_KODS.1) %>%
  select(gads1,gads2,kods)

zalaji17_vasaraji18 <- st_intersection(lauki17_zalaji,lauki18_vasaraji)
zalaji17_vasaraji18 <- st_collection_extract(zalaji17_vasaraji18, "POLYGON")
zalaji17_vasaraji18 <- st_cast(zalaji17_vasaraji18, "POLYGON")  # 33473
zalaji17_vasaraji18$platiba <- st_area(zalaji17_vasaraji18)
zalaji17_vasaraji18 <- zalaji17_vasaraji18 %>%
  filter(as.numeric(platiba) >= 1000) # 6905
zalaji17_vasaraji18 <- zalaji17_vasaraji18 %>%
  rename(gads1 = PIETEIKUMA_GADS,
         gads2 = PIETEIKUMA_GADS.1,
         kods = PIETEIKTAIS_KULTURAS_KODS.1) %>%
  select(gads1,gads2,kods)

zalaji18_vasaraji19 <- st_intersection(lauki18_zalaji,lauki19_vasaraji)
zalaji18_vasaraji19 <- st_collection_extract(zalaji18_vasaraji19, "POLYGON")
zalaji18_vasaraji19 <- st_cast(zalaji18_vasaraji19, "POLYGON")  # 32619
zalaji18_vasaraji19$platiba <- st_area(zalaji18_vasaraji19)
zalaji18_vasaraji19 <- zalaji18_vasaraji19 %>%
  filter(as.numeric(platiba) >= 1000) # 8001
zalaji18_vasaraji19 <- zalaji18_vasaraji19 %>%
  rename(gads1 = PIETEIKUMA_GADS,
         gads2 = PIETEIKUMA_GADS.1,
         kods = PIETEIKTAIS_KULTURAS_KODS.1) %>%
  select(gads1,gads2,kods)

zalaji19_vasaraji20 <- st_intersection(lauki19_zalaji,lauki20_vasaraji)
zalaji19_vasaraji20 <- st_collection_extract(zalaji19_vasaraji20, "POLYGON")
zalaji19_vasaraji20 <- st_cast(zalaji19_vasaraji20, "POLYGON")  # 33260
zalaji19_vasaraji20$platiba <- st_area(zalaji19_vasaraji20)
zalaji19_vasaraji20 <- zalaji19_vasaraji20 %>%
  filter(as.numeric(platiba) >= 1000) # 7442
zalaji19_vasaraji20 <- zalaji19_vasaraji20 %>%
  rename(gads1 = PIETEIKUMA_GADS,
         gads2 = PIETEIKUMA_GADS.1,
         kods = PIETEIKTAIS_KULTURAS_KODS.1) %>%
  select(gads1,gads2,kods)

zalaji20_vasaraji21 <- st_intersection(lauki20_zalaji,lauki21_vasaraji)
zalaji20_vasaraji21 <- st_collection_extract(zalaji20_vasaraji21, "POLYGON")
zalaji20_vasaraji21 <- st_cast(zalaji20_vasaraji21, "POLYGON")  # 32391
zalaji20_vasaraji21$platiba <- st_area(zalaji20_vasaraji21)
zalaji20_vasaraji21 <- zalaji20_vasaraji21 %>%
  filter(as.numeric(platiba) >= 1000) # 7520
zalaji20_vasaraji21 <- zalaji20_vasaraji21 %>%
  rename(gads1 = PIETEIKUMA_GADS,
         gads2 = PERIOD_CODE,
         kods = PRODUCT_CODE) %>%
  select(gads1,gads2,kods)

zalaji21_vasaraji22 <- st_intersection(lauki21_zalaji,lauki22_vasaraji)
zalaji21_vasaraji22 <- st_collection_extract(zalaji21_vasaraji22, "POLYGON")
zalaji21_vasaraji22 <- st_cast(zalaji21_vasaraji22, "POLYGON")  # 27800
zalaji21_vasaraji22$platiba <- st_area(zalaji21_vasaraji22)
zalaji21_vasaraji22 <- zalaji21_vasaraji22 %>%
  filter(as.numeric(platiba) >= 1000) # 6398
zalaji21_vasaraji22 <- zalaji21_vasaraji22 %>%
  rename(gads1 = PERIOD_CODE,
         gads2 = PERIOD_CODE.1,
         kods = PRODUCT_CODE.1) %>%
  select(gads1,gads2,kods)

zalaji22_vasaraji23 <- st_intersection(lauki22_zalaji,lauki23_vasaraji)
zalaji22_vasaraji23 <- st_collection_extract(zalaji22_vasaraji23, "POLYGON")
zalaji22_vasaraji23 <- st_cast(zalaji22_vasaraji23, "POLYGON")  # 32019
zalaji22_vasaraji23$platiba <- st_area(zalaji22_vasaraji23)
zalaji22_vasaraji23 <- zalaji22_vasaraji23 %>%
  filter(as.numeric(platiba) >= 1000) # 6909
zalaji22_vasaraji23 <- zalaji22_vasaraji23 %>%
  rename(gads1 = PERIOD_CODE,
         gads2 = PERIOD_CODE.1,
         kods = PRODUCT_CODE.1) %>%
  select(gads1,gads2,kods)

zalaji23_vasaraji24 <- st_intersection(lauki23_zalaji,lauki24_vasaraji)
zalaji23_vasaraji24 <- st_collection_extract(zalaji23_vasaraji24, "POLYGON")
zalaji23_vasaraji24 <- st_cast(zalaji23_vasaraji24, "POLYGON")  # 26038
zalaji23_vasaraji24$platiba <- st_area(zalaji23_vasaraji24)
zalaji23_vasaraji24 <- zalaji23_vasaraji24 %>%
  filter(as.numeric(platiba) >= 1000) # 4062
zalaji23_vasaraji24 <- zalaji23_vasaraji24 %>%
  rename(gads1 = PERIOD_CODE,
         gads2 = PERIOD_CODE.1,
         kods = PRODUCT_CODE.1) %>%
  select(gads1,gads2,kods)

# joining to one object
zalaji_vasaraji <- bind_rows(zalaji23_vasaraji24, zalaji22_vasaraji23, zalaji21_vasaraji22, zalaji20_vasaraji21,
                             zalaji19_vasaraji20,zalaji18_vasaraji19,zalaji17_vasaraji18,zalaji16_vasaraji17)

# selection of a random 999 polygon subset
set.seed(1);zalaji_vasaraji_poligoni <- zalaji_vasaraji %>% sample_n(999)

st_write(zalaji_vasaraji_poligoni, "./Selected_polygons/14_zalaji_vasaraji.gpkg" )

rm(zalaji16_vasaraji17,zalaji17_vasaraji18,zalaji18_vasaraji19,zalaji19_vasaraji20,zalaji20_vasaraji21,
   zalaji21_vasaraji22,zalaji22_vasaraji23,zalaji23_vasaraji24,zalaji_vasaraji,zalaji_vasaraji_poligoni)

rm(g14)



###### 15 - permanent grassland to winter crops (ilggadīgais zālājs - ziemāji) ----
# Selection criteria:
# 1) Between any two adjacent years there is a change of permanent grasslands (code 710) to winter crops (as defined above)
# 2) The polygon is at least 1000 m2 (to avoid small and odd (e.g., very narrow and long) shapes 
# that could be introduced by selecting overlapping polygons in different databases)

# overlap between adjacent years

zalaji16_ziemaji17 <- st_intersection(lauki16_zalaji,lauki17_ziemaji) 
zalaji16_ziemaji17 <- st_collection_extract(zalaji16_ziemaji17, "POLYGON")
zalaji16_ziemaji17 <- st_cast(zalaji16_ziemaji17, "POLYGON")  # 11526
zalaji16_ziemaji17$platiba <- st_area(zalaji16_ziemaji17)
zalaji16_ziemaji17 <- zalaji16_ziemaji17 %>%
  filter(as.numeric(platiba) >= 1000) # 1933
zalaji16_ziemaji17 <- zalaji16_ziemaji17 %>%
  rename(gads1 = PIETEIKUMA_GADS,
         gads2 = PIETEIKUMA_GADS.1,
         kods = PIETEIKTAIS_KULTURAS_KODS.1) %>%
  select(gads1,gads2,kods)

zalaji17_ziemaji18 <- st_intersection(lauki17_zalaji,lauki18_ziemaji)
zalaji17_ziemaji18 <- st_collection_extract(zalaji17_ziemaji18, "POLYGON")
zalaji17_ziemaji18 <- st_cast(zalaji17_ziemaji18, "POLYGON")  # 6986
zalaji17_ziemaji18$platiba <- st_area(zalaji17_ziemaji18)
zalaji17_ziemaji18 <- zalaji17_ziemaji18 %>%
  filter(as.numeric(platiba) >= 1000) # 1152
zalaji17_ziemaji18 <- zalaji17_ziemaji18 %>%
  rename(gads1 = PIETEIKUMA_GADS,
         gads2 = PIETEIKUMA_GADS.1,
         kods = PIETEIKTAIS_KULTURAS_KODS.1) %>%
  select(gads1,gads2,kods)

zalaji18_ziemaji19 <- st_intersection(lauki18_zalaji,lauki19_ziemaji)
zalaji18_ziemaji19 <- st_collection_extract(zalaji18_ziemaji19, "POLYGON")
zalaji18_ziemaji19 <- st_cast(zalaji18_ziemaji19, "POLYGON")  # 17852
zalaji18_ziemaji19$platiba <- st_area(zalaji18_ziemaji19)
zalaji18_ziemaji19 <- zalaji18_ziemaji19 %>%
  filter(as.numeric(platiba) >= 1000) # 2143
zalaji18_ziemaji19 <- zalaji18_ziemaji19 %>%
  rename(gads1 = PIETEIKUMA_GADS,
         gads2 = PIETEIKUMA_GADS.1,
         kods = PIETEIKTAIS_KULTURAS_KODS.1) %>%
  select(gads1,gads2,kods)

zalaji19_ziemaji20 <- st_intersection(lauki19_zalaji,lauki20_ziemaji)
zalaji19_ziemaji20 <- st_collection_extract(zalaji19_ziemaji20, "POLYGON")
zalaji19_ziemaji20 <- st_cast(zalaji19_ziemaji20, "POLYGON")  # 19669
zalaji19_ziemaji20$platiba <- st_area(zalaji19_ziemaji20)
zalaji19_ziemaji20 <- zalaji19_ziemaji20 %>%
  filter(as.numeric(platiba) >= 1000) # 2067
zalaji19_ziemaji20 <- zalaji19_ziemaji20 %>%
  rename(gads1 = PIETEIKUMA_GADS,
         gads2 = PIETEIKUMA_GADS.1,
         kods = PIETEIKTAIS_KULTURAS_KODS.1) %>%
  select(gads1,gads2,kods)

zalaji20_ziemaji21 <- st_intersection(lauki20_zalaji,lauki21_ziemaji)
zalaji20_ziemaji21 <- st_collection_extract(zalaji20_ziemaji21, "POLYGON")
zalaji20_ziemaji21 <- st_cast(zalaji20_ziemaji21, "POLYGON")  # 22545
zalaji20_ziemaji21$platiba <- st_area(zalaji20_ziemaji21)
zalaji20_ziemaji21 <- zalaji20_ziemaji21 %>%
  filter(as.numeric(platiba) >= 1000) # 2432
zalaji20_ziemaji21 <- zalaji20_ziemaji21 %>%
  rename(gads1 = PIETEIKUMA_GADS,
         gads2 = PERIOD_CODE,
         kods = PRODUCT_CODE) %>%
  select(gads1,gads2,kods)

zalaji21_ziemaji22 <- st_intersection(lauki21_zalaji,lauki22_ziemaji)
zalaji21_ziemaji22 <- st_collection_extract(zalaji21_ziemaji22, "POLYGON")
zalaji21_ziemaji22 <- st_cast(zalaji21_ziemaji22, "POLYGON")  # 24041
zalaji21_ziemaji22$platiba <- st_area(zalaji21_ziemaji22)
zalaji21_ziemaji22 <- zalaji21_ziemaji22 %>%
  filter(as.numeric(platiba) >= 1000) # 2874
zalaji21_ziemaji22 <- zalaji21_ziemaji22 %>%
  rename(gads1 = PERIOD_CODE,
         gads2 = PERIOD_CODE.1,
         kods = PRODUCT_CODE.1) %>%
  select(gads1,gads2,kods)

zalaji22_ziemaji23 <- st_intersection(lauki22_zalaji,lauki23_ziemaji)
zalaji22_ziemaji23 <- st_collection_extract(zalaji22_ziemaji23, "POLYGON")
zalaji22_ziemaji23 <- st_cast(zalaji22_ziemaji23, "POLYGON")  # 23143
zalaji22_ziemaji23$platiba <- st_area(zalaji22_ziemaji23)
zalaji22_ziemaji23 <- zalaji22_ziemaji23 %>%
  filter(as.numeric(platiba) >= 1000) # 2405
zalaji22_ziemaji23 <- zalaji22_ziemaji23 %>%
  rename(gads1 = PERIOD_CODE,
         gads2 = PERIOD_CODE.1,
         kods = PRODUCT_CODE.1) %>%
  select(gads1,gads2,kods)

zalaji23_ziemaji24 <- st_intersection(lauki23_zalaji,lauki24_ziemaji)
zalaji23_ziemaji24 <- st_collection_extract(zalaji23_ziemaji24, "POLYGON")
zalaji23_ziemaji24 <- st_cast(zalaji23_ziemaji24, "POLYGON")  # 21875
zalaji23_ziemaji24$platiba <- st_area(zalaji23_ziemaji24)
zalaji23_ziemaji24 <- zalaji23_ziemaji24 %>%
  filter(as.numeric(platiba) >= 1000) # 1532
zalaji23_ziemaji24 <- zalaji23_ziemaji24 %>%
  rename(gads1 = PERIOD_CODE,
         gads2 = PERIOD_CODE.1,
         kods = PRODUCT_CODE.1) %>%
  select(gads1,gads2,kods)

# joining to one object
zalaji_ziemaji <- bind_rows(zalaji23_ziemaji24, zalaji22_ziemaji23, zalaji21_ziemaji22, zalaji20_ziemaji21,
                            zalaji19_ziemaji20,zalaji18_ziemaji19,zalaji17_ziemaji18,zalaji16_ziemaji17)

# selection of a random 999 polygon subset
set.seed(1);zalaji_ziemaji_poligoni <- zalaji_ziemaji %>% sample_n(999)

st_write(zalaji_ziemaji_poligoni, "./Selected_polygons/15_zalaji_ziemaji.gpkg" )

rm(zalaji16_ziemaji17,zalaji17_ziemaji18,zalaji18_ziemaji19,zalaji19_ziemaji20,zalaji20_ziemaji21,
   zalaji21_ziemaji22,zalaji22_ziemaji23,zalaji23_ziemaji24,zalaji_ziemaji,zalaji_ziemaji_poligoni)



###### 16 - permanent grassland to cultivated grassland (ilggadīgais zālājs - kultivētais zālājs) ----
# Selection criteria:
# 1) Between any two adjacent years there is a change of permanent grasslands (code 710) to cultivated grasslands (as defined above)
# 2) The polygon is at least 1000 m2 (to avoid small and odd (e.g., very narrow and long) shapes 
# that could be introduced by selecting overlapping polygons in different databases)

# overlap between adjacent years

zalaji16_kultivetie17 <- st_intersection(lauki16_zalaji,lauki17_kultivetie) 
zalaji16_kultivetie17 <- st_collection_extract(zalaji16_kultivetie17, "POLYGON")
zalaji16_kultivetie17 <- st_cast(zalaji16_kultivetie17, "POLYGON")  # 21155
zalaji16_kultivetie17$platiba <- st_area(zalaji16_kultivetie17)
zalaji16_kultivetie17 <- zalaji16_kultivetie17 %>%
  filter(as.numeric(platiba) >= 1000) # 4949
zalaji16_kultivetie17 <- zalaji16_kultivetie17 %>%
  rename(gads1 = PIETEIKUMA_GADS,
         gads2 = PIETEIKUMA_GADS.1,
         kods = PIETEIKTAIS_KULTURAS_KODS.1) %>%
  select(gads1,gads2,kods)

zalaji17_kultivetie18 <- st_intersection(lauki17_zalaji,lauki18_kultivetie)
zalaji17_kultivetie18 <- st_collection_extract(zalaji17_kultivetie18, "POLYGON")
zalaji17_kultivetie18 <- st_cast(zalaji17_kultivetie18, "POLYGON")  # 25162
zalaji17_kultivetie18$platiba <- st_area(zalaji17_kultivetie18)
zalaji17_kultivetie18 <- zalaji17_kultivetie18 %>%
  filter(as.numeric(platiba) >= 1000) # 6321
zalaji17_kultivetie18 <- zalaji17_kultivetie18 %>%
  rename(gads1 = PIETEIKUMA_GADS,
         gads2 = PIETEIKUMA_GADS.1,
         kods = PIETEIKTAIS_KULTURAS_KODS.1) %>%
  select(gads1,gads2,kods)

zalaji18_kultivetie19 <- st_intersection(lauki18_zalaji,lauki19_kultivetie)
zalaji18_kultivetie19 <- st_collection_extract(zalaji18_kultivetie19, "POLYGON")
zalaji18_kultivetie19 <- st_cast(zalaji18_kultivetie19, "POLYGON")  # 29089
zalaji18_kultivetie19$platiba <- st_area(zalaji18_kultivetie19)
zalaji18_kultivetie19 <- zalaji18_kultivetie19 %>%
  filter(as.numeric(platiba) >= 1000) # 6388
zalaji18_kultivetie19 <- zalaji18_kultivetie19 %>%
  rename(gads1 = PIETEIKUMA_GADS,
         gads2 = PIETEIKUMA_GADS.1,
         kods = PIETEIKTAIS_KULTURAS_KODS.1) %>%
  select(gads1,gads2,kods)

zalaji19_kultivetie20 <- st_intersection(lauki19_zalaji,lauki20_kultivetie)
zalaji19_kultivetie20 <- st_collection_extract(zalaji19_kultivetie20, "POLYGON")
zalaji19_kultivetie20 <- st_cast(zalaji19_kultivetie20, "POLYGON")  # 29673
zalaji19_kultivetie20$platiba <- st_area(zalaji19_kultivetie20)
zalaji19_kultivetie20 <- zalaji19_kultivetie20 %>%
  filter(as.numeric(platiba) >= 1000) # 5948
zalaji19_kultivetie20 <- zalaji19_kultivetie20 %>%
  rename(gads1 = PIETEIKUMA_GADS,
         gads2 = PIETEIKUMA_GADS.1,
         kods = PIETEIKTAIS_KULTURAS_KODS.1) %>%
  select(gads1,gads2,kods)

zalaji20_kultivetie21 <- st_intersection(lauki20_zalaji,lauki21_kultivetie)
zalaji20_kultivetie21 <- st_collection_extract(zalaji20_kultivetie21, "POLYGON")
zalaji20_kultivetie21 <- st_cast(zalaji20_kultivetie21, "POLYGON")  # 30488
zalaji20_kultivetie21$platiba <- st_area(zalaji20_kultivetie21)
zalaji20_kultivetie21 <- zalaji20_kultivetie21 %>%
  filter(as.numeric(platiba) >= 1000) # 6110
zalaji20_kultivetie21 <- zalaji20_kultivetie21 %>%
  rename(gads1 = PIETEIKUMA_GADS,
         gads2 = PERIOD_CODE,
         kods = PRODUCT_CODE) %>%
  select(gads1,gads2,kods)

zalaji21_kultivetie22 <- st_intersection(lauki21_zalaji,lauki22_kultivetie)
zalaji21_kultivetie22 <- st_collection_extract(zalaji21_kultivetie22, "POLYGON")
zalaji21_kultivetie22 <- st_cast(zalaji21_kultivetie22, "POLYGON")  # 24286
zalaji21_kultivetie22$platiba <- st_area(zalaji21_kultivetie22)
zalaji21_kultivetie22 <- zalaji21_kultivetie22 %>%
  filter(as.numeric(platiba) >= 1000) # 3711
zalaji21_kultivetie22 <- zalaji21_kultivetie22 %>%
  rename(gads1 = PERIOD_CODE,
         gads2 = PERIOD_CODE.1,
         kods = PRODUCT_CODE.1) %>%
  select(gads1,gads2,kods)

zalaji22_kultivetie23 <- st_intersection(lauki22_zalaji,lauki23_kultivetie)
zalaji22_kultivetie23 <- st_collection_extract(zalaji22_kultivetie23, "POLYGON")
zalaji22_kultivetie23 <- st_cast(zalaji22_kultivetie23, "POLYGON")  # 25124
zalaji22_kultivetie23$platiba <- st_area(zalaji22_kultivetie23)
zalaji22_kultivetie23 <- zalaji22_kultivetie23 %>%
  filter(as.numeric(platiba) >= 1000) # 4973
zalaji22_kultivetie23 <- zalaji22_kultivetie23 %>%
  rename(gads1 = PERIOD_CODE,
         gads2 = PERIOD_CODE.1,
         kods = PRODUCT_CODE.1) %>%
  select(gads1,gads2,kods)

zalaji23_kultivetie24 <- st_intersection(lauki23_zalaji,lauki24_kultivetie)
zalaji23_kultivetie24 <- st_collection_extract(zalaji23_kultivetie24, "POLYGON")
zalaji23_kultivetie24 <- st_cast(zalaji23_kultivetie24, "POLYGON")  # 23885
zalaji23_kultivetie24$platiba <- st_area(zalaji23_kultivetie24)
zalaji23_kultivetie24 <- zalaji23_kultivetie24 %>%
  filter(as.numeric(platiba) >= 1000) # 2880
zalaji23_kultivetie24 <- zalaji23_kultivetie24 %>%
  rename(gads1 = PERIOD_CODE,
         gads2 = PERIOD_CODE.1,
         kods = PRODUCT_CODE.1) %>%
  select(gads1,gads2,kods)


# joining to one object
zalaji_kultivetie <- bind_rows(zalaji23_kultivetie24, zalaji22_kultivetie23, zalaji21_kultivetie22, zalaji20_kultivetie21,
                               zalaji19_kultivetie20,zalaji18_kultivetie19,zalaji17_kultivetie18,zalaji16_kultivetie17)

# selection of a random 999 polygon subset
set.seed(1);zalaji_kultivetie_poligoni <- zalaji_kultivetie %>% sample_n(999)

st_write(zalaji_kultivetie_poligoni, "./Selected_polygons/16_zalaji_kultivetie.gpkg" )

rm(zalaji16_kultivetie17,zalaji17_kultivetie18,zalaji18_kultivetie19,zalaji19_kultivetie20,zalaji20_kultivetie21,
   zalaji21_kultivetie22,zalaji22_kultivetie23,zalaji23_kultivetie24,zalaji_kultivetie,zalaji_kultivetie_poligoni)


#### EU habitat polygons ----

# First, a division in coniferous and deciduous trees based on tree species

# coniferous tree species
skujkoki <- c(1,3,13,14,15,22,23,28,29) 

# deciduous tree species
lapkoki <- c(8,9,10,11,12,16,17,18,21,24,25,26,27,32,35,50,61,62,63,64,65,66,67,69,4,6,8,9,19,20,68) 

# Division into deciduous and coniferous forests is based on growing stock proportion coefficient in this study
# This coefficient, ranging from 1 to 10, indicates the relative contribution of each tree species to the 
# total growing stock of a forest stand, with higher values representing a greater proportion. 
# For this analysis, only forest stands in which the respective tree species groups had a coefficient of  
# 9 or 10 were selected. 

# sums of stock from all trees present in the stand
mvr24_dalijums <- mvr24 %>% 
  mutate (skujkoki = 
            ifelse(s10 %in% skujkoki, k10, 0) +
            ifelse(s11 %in% skujkoki, k11, 0) +
            ifelse(s12 %in% skujkoki, k12, 0) +
            ifelse(s13 %in% skujkoki, k13, 0) +
            ifelse(s14 %in% skujkoki, k14, 0))

mvr24_dalijums <- mvr24_dalijums %>% 
  mutate (lapkoki = 
            ifelse(s10 %in% lapkoki, k10, 0) +
            ifelse(s11 %in% lapkoki, k11, 0) +
            ifelse(s12 %in% lapkoki, k12, 0) +
            ifelse(s13 %in% lapkoki, k13, 0) +
            ifelse(s14 %in% lapkoki, k14, 0))

# only such polygons are retained, where the total area of a polygon is the same as total forest area
mvr24_dalijums <- mvr24_dalijums %>%
  filter(plat == expl_mezs)

rm(lapkoki,skujkoki)

# habitat data preparation
biotopi <- st_cast(biotopi, "MULTIPOLYGON") 
biotopi <- st_cast(biotopi, "POLYGON") # to divide multipolygon into separate polygons

biotopi <- biotopi %>%
  select(OBJECTID,ID,CODE_EC,NAME_EC,VARIANT_EC,OBS_DATE,OBSERVER,LASTEDIT_DATE,GlobalID,Grupa) 



##### 21 - deciduous forests (lapkoku meži) ----
# Selection criteria:
# 1) >8 growing stock of deciduous trees
# 2) age group above 3 (vgr > 3)
# 3) last year of felling before the study period (p_cirg <2016)
# 4) overlap with EU habitat
# 5) observed in 2020 or later (by OBS_DATE)
# 6) the polygon is at least 1000 m2 (to avoid small and odd (e.g., very narrow and long) shapes 
# that could be introduced by selecting overlapping polygons in different databases)

mezi_lapk <- mvr24_dalijums %>%
  filter(lapkoki > 8)  %>%
  filter(vgr > 3) %>%
  filter(p_cirg < 2016) # to avoid discrepancies in database

# overlaps
mezi_lapk_biotopi <- st_intersection(biotopi, mezi_lapk)
summary(mezi_lapk_biotopi$geom) 

mezi_lapk_biotopi <- mezi_lapk_biotopi %>%
  filter(OBS_DATE > "2019-12-31 23:59:00") 

mezi_lapk_biotopi <- st_collection_extract(mezi_lapk_biotopi, "POLYGON") 
summary(mezi_lapk_biotopi$geom) 

mezi_lapk_biotopi <- st_cast(mezi_lapk_biotopi, "POLYGON") 

mezi_lapk_biotopi$platiba <- st_area(mezi_lapk_biotopi)
mezi_lapk_biotopi_f <- mezi_lapk_biotopi %>%
  filter(as.numeric(platiba) >= 1000)

# selection of a random 999 polygon subset
set.seed(1);mezi_lapk_biotopi_f <- mezi_lapk_biotopi_f %>% sample_n(999)

st_write(mezi_lapk_biotopi_f,"./Selected_polygons/21_mezi_lapk_biotopi.gpkg")

rm(mezi_lapk,mezi_lapk_biotopi,mezi_lapk_biotopi_f)


##### 22 - coniferous forests (skujkoku meži) ----
  # Selection criteria:
  # 1) >8 growing stock of coniferous trees
  # 2) age group above 3 (vgr > 3)
  # 3) last year of felling before the study period (p_cirg <2016)
  # 4) overlap with EU habitat
  # 5) observed in 2020 or later (by OBS_DATE)
  # 6) the polygon is at least 1000 m2 (to avoid small and odd (e.g., very narrow and long) shapes 
  # that could be introduced by selecting overlapping polygons in different databases)

mezi_skujk <- mvr24_dalijums %>%
  filter(skujkoki > 8)  %>%
  filter(vgr > 3) %>%
  filter(p_cirg < 2016) # to avoid discrepancies in database

mezi_skujk_biotopi <- st_intersection(biotopi, mezi_skujk)
summary(mezi_skujk_biotopi$geom) 

mezi_skujk_biotopi <- mezi_skujk_biotopi %>%
  filter(OBS_DATE > "2019-12-31 23:59:00") 

mezi_skujk_biotopi <- st_collection_extract(mezi_skujk_biotopi, "POLYGON") 
summary(mezi_skujk_biotopi$geom)

mezi_skujk_biotopi <- st_cast(mezi_skujk_biotopi, "POLYGON") 

mezi_skujk_biotopi$platiba <- st_area(mezi_skujk_biotopi)
mezi_skujk_biotopi_f <- mezi_skujk_biotopi %>%
  filter(as.numeric(platiba) >= 1000) 

# selection of a random 999 polygon subset
set.seed(1);mezi_skujk_biotopi_f <- mezi_skujk_biotopi_f %>% sample_n(999)

st_write(mezi_skujk_biotopi_f,"./Selected_polygons/22_mezi_skujk_biotopi.gpkg")

rm(mezi_skujk,mezi_skujk_biotopi,mezi_skujk_biotopi_f)



##### 23 - mires (purvi) ----
# Selection criteria
# 1) habitats 7110*, 7120, 7140, 7150 un 7230 
# 2) observed in 2020 or later (by OBS_DATE)
# 3) the polygon is at least 1000 m2 (harmonisation of criteria for all groups)

purvi_biotopi <- biotopi %>%
  filter(CODE_EC %in% c("7110*", "7120", "7140", "7230")) %>%
  filter(OBS_DATE > "2019-12-31 23:59:00")

purvi_biotopi <- purvi_biotopi %>%
  filter(as.numeric(Shape_Area) >= 1000) 

# selection of a random 999 polygon subset
set.seed(1);purvi_poligoni <- purvi_biotopi %>% sample_n(999)

st_write(purvi_poligoni, "./Selected_polygons/23_purvi.gpkg" )

rm(purvi_biotopi,purvi_poligoni)



##### 24 - heathlands (virsāji) ----
# Selection criteria
# 1) habitat 4010 / 4030
# 2) observed in 2018 or later (by OBS_DATE, criterion different from other groups because of limited polygons)
# 3) the polygon is at least 1000 m2 (harmonisation of criteria for all groups)

virsaji_biotopi <- biotopi %>%
  filter(CODE_EC %in% c("4010", "4030")) %>%
  filter(OBS_DATE > "2017-12-31 23:59:00")

virsaji_biotopi <- virsaji_biotopi %>%
  filter(as.numeric(Shape_Area) >= 1000)

st_write(virsaji_biotopi, "./Selected_polygons/24_virsaji.gpkg" )

rm(virsaji_biotopi)



# grasslands
# Selection criteria:
# 1) Habitat division:
#     Xerophilous - 6110, 6120, 6210, 6230 (type 1,2), 2130
#     Mesophilous - 6270 (type 1, 2), 6510 (type 1)
#     Hygrophilous - 6270(type 3), 6450, 6510 (type 2),6410
# 2) observed in 2020 or later (by OBS_DATE)
# 3) the polygon is at least 1000 m2 (harmonisation of criteria for all groups)

biotopi <- biotopi %>%
  st_make_valid() %>%
  st_collection_extract("POLYGON")

biotopi_2020 <- biotopi %>%
  filter(OBS_DATE > "2019-12-31 23:59:00") 

biotopi_unique <- biotopi %>%
  distinct(CODE_EC)

# filtering into groups
sausie <- c("6110*","6120*","6210","2130*")
sausie_z <- biotopi_2020 %>%
  filter(CODE_EC %in% sausie)
slapjie <- c("6450","6410")
slapjie_z <- biotopi_2020 %>%
  filter(CODE_EC %in% slapjie)

b6230_1_2 <- biotopi_2020 %>%
  filter(CODE_EC == "6230*", VARIANT_EC %in% c("1", "2"))
b6270_1_2 <- biotopi_2020 %>%
  filter(CODE_EC == "6270*", VARIANT_EC %in% c("1", "2")) 
b6270_3 <- biotopi_2020 %>%
  filter(CODE_EC == "6270*", VARIANT_EC == "3")
b6510_1 <- biotopi_2020 %>%
  filter(CODE_EC == "6510", VARIANT_EC == "1")
b6510_2 <- biotopi_2020 %>%
  filter(CODE_EC == "6510", VARIANT_EC == "2")



##### 25 - xerophilous grasslands (zālāji, mazražīgie) ----

zalaji_sausie <- bind_rows(sausie_z,b6230_1_2)
zalaji_sausie$platiba <- st_area(zalaji_sausie)
zalaji_sausie <- zalaji_sausie %>%
  filter(as.numeric(platiba) >= 1000)

# no random subset, less than 1000 polygons
st_write(zalaji_sausie, "./Selected_polygons/25_zalaji_mazrazigie.gpkg" )

rm(sausie_z,b6230_1_2,zalaji_sausie)



##### 26 - xerophilous grasslands (zālāji, mēreni mitrie) ----

zalaji_mitrie <- bind_rows(b6270_1_2,b6510_1)
zalaji_mitrie$platiba <- st_area(zalaji_mitrie)
zalaji_mitrie <- zalaji_mitrie %>%
  filter(as.numeric(platiba) >= 1000)

# selection of a random 999 polygon subset
set.seed(1);zalaji_mitrie_poligoni <- zalaji_mitrie %>% sample_n(999)
st_write(zalaji_mitrie_poligoni, "./Selected_polygons/26_zalaji_mereni_mitrie.gpkg" )

rm(b6270_1_2,b6510_1,zalaji_mitrie,zalaji_mitrie_poligoni)



##### 27 - hygrophilous grasslands (zālāji, mitrie) ----

zalaji_slapjie <- bind_rows(slapjie_z,b6270_3,b6510_2)
zalaji_slapjie$platiba <- st_area(zalaji_slapjie)
zalaji_slapjie <- zalaji_slapjie %>%
  filter(as.numeric(platiba) >= 1000)

# selection of a random 999 polygon subset
set.seed(1);zalaji_slapjie_poligoni <- zalaji_slapjie %>% sample_n(999)
st_write(zalaji_slapjie_poligoni, "./Selected_polygons/27_zalaji_mitrie_slapjie.gpkg" )

rm(slapjie_z,b6270_3,b6510_2,zalaji_slapjie,zalaji_slapjie_poligoni)




#### Forest felling ----

# In addition to tree type, a division into final felling and partial felling (by codes in column p_cirp)

# Final felling (kailcirtes)
kailcirte <- c(11,13,17,31,41,51,61,62,81,82)
kailcirte <- as.character(kailcirte)

#### Partial felling
ccirte <- c(14,16,18,21,22,30,42,52,53,91,92)
ccirte <- as.character(ccirte)



##### 31 - final felling in deciduous forests (kailcirtes lapkoku mežos) ----
# Selection criteria:
# 1) >8 growing stock of deciduous trees
# 2) final felling (p_cirp = 11,13,17,31,41,51,61,62,81,82)
# 3) year of felling is 2019 - 2023
# 4) the polygon is at least 1000 m2 (harmonisation of criteria for all groups)

lapk_kc <- mvr24_dalijums %>%
  filter(lapkoki > 8)  %>%
  filter(p_cirp %in% kailcirte) %>%
  filter(p_cirg < 2024 & p_cirg > 2016)

lapk_kc_f <- lapk_kc %>%
  filter(as.numeric(shape_Area) >= 1000)

# selection of a random 999 polygon subset
set.seed(1);lapk_kc_poligoni <- lapk_kc_f %>% sample_n(999)
st_write(lapk_kc_poligoni, "./Selected_polygons/31_mezi_lapk_kailcirte.gpkg" )

rm(lapk_kc,lapk_kc_f,lapk_kc_poligoni)



##### 32 - final felling in coniferous forests (kailcirtes skujkoku mežos) ----
# Selection criteria:
# 1) # 1) >8 growing stock of coniferous trees
# 2) final felling (p_cirp = 11,13,17,31,41,51,61,62,81,82)
# 3) year of felling is 2019 - 2023
# 4) the polygon is at least 1000 m2 (harmonisation of criteria for all groups)

skujk_kc <- mvr24_dalijums %>%
  filter(skujkoki > 8)  %>%
  filter(p_cirp %in% kailcirte) %>%
  filter(p_cirg < 2024 & p_cirg > 2016) 

skujk_kc_f <- skujk_kc %>%
  filter(as.numeric(shape_Area) >= 1000) 

# selection of a random 999 polygon subset
set.seed(1);skujk_kc_poligoni <- skujk_kc %>% sample_n(999)
st_write(skujk_kc_poligoni, "./Selected_polygons/32_mezi_skujk_kailcirte.gpkg" )

rm(skujk_kc,skujk_kc_f,skujk_kc_poligoni, kailcirte)



##### 33 - partial felling in deciduous forests (cita cirte lapkoku mežos) ----
# Selection criteria:
# 1) >8 growing stock of deciduous trees
# 2) partial felling (p_cirp = 14,16,18,21,22,30,42,52,53,91,92)
# 3) year of felling is 2019 - 2023
# 4) the polygon is at least 1000 m2 (harmonisation of criteria for all groups)

lapk_cc <- mvr24_dalijums %>%
  filter(lapkoki > 8)  %>%
  filter(p_cirp %in% ccirte) %>%
  filter(p_cirg < 2024 & p_cirg > 2016) 

lapk_cc_f <- lapk_cc %>%
  filter(as.numeric(shape_Area) >= 1000)

# selection of a random 999 polygon subset
set.seed(1);lapk_cc_poligoni <- lapk_cc_f %>% sample_n(999)
st_write(lapk_cc_poligoni, "./Selected_polygons/33_mezi_lapk_citacirte.gpkg" )

rm(lapk_cc,lapk_cc_f,lapk_cc_poligoni)



##### 34 - partial felling in coniferous forests (cita cirte skujkoku mežos) ----
# Selection criteria:
# 1) >8 growing stock of coniferous trees
# 2) partial felling (p_cirp = 14,16,18,21,22,30,42,52,53,91,92)
# 3) year of felling is 2019 - 2023
# 4) the polygon is at least 1000 m2 (harmonisation of criteria for all groups)

skujk_cc <- mvr24_dalijums %>%
  filter(skujkoki > 8)  %>%
  filter(p_cirp %in% ccirte) %>%
  filter(p_cirg < 2024 & p_cirg > 2016) # 

skujk_cc_f <- skujk_cc %>%
  filter(as.numeric(shape_Area) >= 1000) 

# selection of a random 999 polygon subset
set.seed(1);skujk_cc_poligoni <- skujk_cc_f %>% sample_n(999)
st_write(skujk_cc_poligoni, "./Selected_polygons/34_mezi_skujk_citacirte.gpkg" )

rm(skujk_cc,skujk_cc_f,skujk_cc_poligoni,ccirte,mvr24,mvr24_dalijums)




#### Post-processing ----
# Four groups are arranged depending on environment type and whether stability or disturbance will be analysed

##### Group 1 - unchanged arable lands ----
# The whole study period will be analysed in this group
g11 <- sf::read_sf("./Selected_polygons/11_LIZ_vasaraji.gpkg")
g12 <- sf::read_sf("./Selected_polygons/12_LIZ_ziemaji.gpkg")
g13 <- sf::read_sf("./Selected_polygons/13_LIZ_kultivetie_zalaji.gpkg")


g11 <- g11 %>%
  select(geom, PRODUCT_CODE) %>%
  mutate(grupa = 11)
g12 <- g12 %>%
  select(geom, PRODUCT_CODE) %>%
  mutate(grupa = 12)
g13 <- g13 %>%
  select(geom, PRODUCT_CODE) %>%
  mutate(grupa = 13)

grupa1 <- bind_rows(g11,g12,g13)
grupa1 <- grupa1 %>%
  mutate(ID = row_number())
st_write(grupa1,"./Selected_polygons/00_grupa1.gpkg")



##### Group 2 - grassland transformation to arable lands ----
# In this group, only years before and after will be analysed
g14 <- sf::read_sf("./Selected_polygons/14_zalaji_vasaraji1.gpkg")
g15 <- sf::read_sf("./Selected_polygons/15_zalaji_ziemaji.gpkg")
g16 <- sf::read_sf("./Selected_polygons/16_zalaji_kultivetie.gpkg")

# geometry, code (crop), year beore and year after
g14 <- g14 %>%
  select(geom,kods,gads1,gads2) %>%
  mutate(grupa = 14)
g15 <- g15 %>%
  select(geom,kods,gads1,gads2) %>%
  mutate(grupa = 15)
g16 <- g16 %>%
  select(geom,kods,gads1,gads2) %>%
  mutate(grupa = 16)

grupa2 <- bind_rows(g14,g15,g16)
grupa2 <- grupa2 %>%
  mutate(ID = row_number())
st_write(grupa2,"./Selected_polygons/00_grupa2.gpkg")


##### Group 3 - EU habitats ----
# In this group, only observation year and all years before it will be analysed
g21 <- sf::read_sf("./Selected_polygons/21_mezi_lapk_biotopi.gpkg")
g22 <- sf::read_sf("./Selected_polygons/22_mezi_skujk_biotopi.gpkg")
g23 <- sf::read_sf("./Selected_polygons/23_purvi.gpkg")
g24 <- sf::read_sf("./Selected_polygons/24_virsaji.gpkg")
g25 <- sf::read_sf("./Selected_polygons/25_zalaji_mazrazigie.gpkg")
g26 <- sf::read_sf("./Selected_polygons/26_zalaji_mereni_mitrie.gpkg")
g27 <- sf::read_sf("./Selected_polygons/27_zalaji_mitrie_slapjie.gpkg")

# geometry, habitat codes, observation date, stock of coniferous and deciduous trees
g21 <- g21 %>%
  select(geom,CODE_EC,NAME_EC,VARIANT_EC,OBS_DATE,skujkoki,lapkoki) %>%
  mutate(gads = year(OBS_DATE),
         grupa = 21)
g22 <- g22 %>%
  select(geom,CODE_EC,NAME_EC,VARIANT_EC,OBS_DATE,skujkoki,lapkoki) %>%
  mutate(gads = year(OBS_DATE),
         grupa = 22)
g23 <- g23 %>%
  select(geom,CODE_EC,NAME_EC,VARIANT_EC,OBS_DATE) %>%
  mutate(gads = year(OBS_DATE),
         grupa = 23)
g24 <- g24 %>%
  select(geom,CODE_EC,NAME_EC,VARIANT_EC,OBS_DATE) %>%
  mutate(gads = year(OBS_DATE),
         grupa = 24)
g25 <- g25 %>%
  select(geom,CODE_EC,NAME_EC,VARIANT_EC,OBS_DATE) %>%
  mutate(gads = year(OBS_DATE),
         grupa = 25)
g26 <- g26 %>%
  select(geom,CODE_EC,NAME_EC,VARIANT_EC,OBS_DATE) %>%
  mutate(gads = year(OBS_DATE),
         grupa = 26)
g27 <- g27 %>%
  select(geom,CODE_EC,NAME_EC,VARIANT_EC,OBS_DATE) %>%
  mutate(gads = year(OBS_DATE),
         grupa = 27)

grupa3 <- bind_rows(g21,g22,g23,g24,g25,g26,g27)
grupa3 <- grupa3 %>%
  mutate(ID = row_number())
st_write(grupa3,"./Selected_polygons/00_grupa3.gpkg")



##### Group 4 - Forest felling ----
# In this group, only year before and year after felling will be analysed
g31 <- sf::read_sf("./Selected_polygons/31_mezi_lapk_kailcirte.gpkg")
g32 <- sf::read_sf("./Selected_polygons/32_mezi_skujk_kailcirte.gpkg")
g33 <- sf::read_sf("./Selected_polygons/33_mezi_lapk_citacirte.gpkg")
g34 <- sf::read_sf("./Selected_polygons/34_mezi_skujk_citacirte.gpkg")

# geometry, age group, felling year and type, coniferous and deciduous forest stock
g31 <- g31 %>%
  select(geom,vgr,p_cirp,p_cirg,gk,skujkoki,lapkoki) %>%
  rename(gads = p_cirg) %>%
  mutate(grupa = 31)
g32 <- g32 %>%
  select(geom,vgr,p_cirp,p_cirg,gk,skujkoki,lapkoki) %>%
  rename(gads = p_cirg) %>%
  mutate(grupa = 32)
g33 <- g33 %>%
  select(geom,vgr,p_cirp,p_cirg,gk,skujkoki,lapkoki) %>%
  rename(gads = p_cirg) %>%
  mutate(grupa = 33)
g34 <- g34 %>%
  select(geom,vgr,p_cirp,p_cirg,gk,skujkoki,lapkoki) %>%
  rename(gads = p_cirg) %>%
  mutate(grupa = 34)

grupa4 <- bind_rows(g31,g32,g33,g34)
grupa4 <- grupa4 %>%
  mutate(ID = row_number())
st_write(grupa4,"./Selected_polygons/00_grupa4.gpkg")


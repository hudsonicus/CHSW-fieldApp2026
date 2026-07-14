# set working directory
#setwd("S:/Protection/SIB - Biodiversite/1_FAUNE/OISEAUX/Martinet ramoneur - Chaetura pelagica/Projet Telemetrie/AnalyseDataMotus/R/2024/")

# load data #####################################################################

setwd("C:/Users/BeginMarchandC/OneDrive - EC-EC/4_Martinets/Nidification en milieu naturel/Motus/field_app_2026/SGdata2026")

require(dplyr)
require(readr)
require(lubridate)

detection_files <- list.files(pattern = ".csv")
station_names <- stringr::str_split_i(detection_files, "_", 1)
station_names
detection_files  <- setNames(detection_files, station_names)
combined_data <- purrr::map(detection_files, read_csv, ) %>%
  bind_rows(.id = "name") %>%
  mutate(time = as_datetime(ts))

combined_data$ant <- as.character(combined_data$ant)

require(motus) 
sql.motus <- tagme(195, update = F, new = F, dir = "R:/MOTUS_DATA")

tbl.antDeps <- tbl(sql.motus, "antDeps") %>%
  collect()

tbl.recvDeps <- tbl(sql.motus, "recvDeps") %>%
  collect()

tbl.recv <- tbl.recvDeps %>%
  left_join(tbl.antDeps, by = "deployID") %>%
  dplyr::filter(status == "active",
         projectID %in% c(195))

# 
# recvBearings <- tbl.recv %>%
#   dplyr::filter(!is.na(stationName), !is.na(bearing), bearing != 0, !is.na(antennaType), !antennaType %in% c("none", "omni-whip", "omni-mast", "monopole", "monopole-da", "monopole-maple") ) %>%
#   select(deployID, stationName, latitude, longitude, bearing, antennaType, projectID) %>%
#   distinct() %>%
#   mutate(range = ifelse(antennaType %in% c("yagi-5", "yagi-5-maple", "yagi-3", "yagi-4", "yagi-6", "custom-6", "yagi-3-sam", "yagi-5cp-sam", "yagi-3-maple"), 5, 15), # for antenna's line length
#          width = ifelse(antennaType %in% c("yagi-5", "yagi-5-maple", "yagi-3", "yagi-4", "yagi-6", "custom-6", "yagi-3-sam", "yagi-5cp-sam", "yagi-3-maple"), 2000, 5000)) # for conic buffer's width
# 
# write.csv(recvBearings, "recvBearings2026.csv", row.names = F)
# 
# recvOmni <- tbl.recv %>%
#   dplyr::filter(!is.na(stationName),
#                 antennaType %in% c("omni-whip", "omni-mast", "monopole", "monopole-da", "monopole-maple", "j-pole")) %>%
#   select(deployID, stationName, latitude, longitude, bearing, projectID) %>%
#   distinct()
# 
# write.csv(recvOmni, "recvOmni2026.csv", row.names = F)

# 
app.file <- combined_data %>%
  left_join(distinct(select(tbl.recv, name, latitude, longitude, port, bearing)), by = c("name"="name", "ant"="port"))

saveRDS(app.file, "C:/Users/BeginMarchandC/OneDrive - EC-EC/4_Martinets/Nidification en milieu naturel/Motus/field_app_2026/app.file.rds")
# motus data (from motus195_template.R)
#app.file <- readRDS("project-195_df.allruns_2024.rds")

# tag deployments
#tag.deps <- read_xlsx("MARA_BandsAndTags_2024.xlsx")

# load motus stations antenna range shapefile
# stations_shp <- read_sf(rstudioapi::selectFile())
# stations_shp  <- janitor::clean_names(stations_shp)
# stations_shp$bearing <- ifelse(is.na(stations_shp$bearing), 
#                                "omni", 
#                                as.character(round(as.numeric(stations_shp$bearing))))
# stations_shp$name <- gsub("\"", "", stations_shp$station_na)
# write_sf(stations_shp, "station_shp.shp")
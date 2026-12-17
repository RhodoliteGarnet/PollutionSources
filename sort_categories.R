# A function to sort PSCAA data into categories, geocode addresses, set crs
sort_categories <- function(pscaa_sources, map_crs) {

#-------------------------------------------------------------
# filter dataframe to important criteria - not currently used
#tracked_emissions <-pscaa_sources |> filter(EmissionTracked == TRUE) |>
#  geocode_addresses(use_multi_methods = TRUE) |>
#  st_as_sf(coords = c("long", "lat"), crs = map_crs)
#permitted_sources <- pscaa_sources |> filter(OperatingPermit == TRUE) |>
#  geocode_addresses(use_multi_methods = TRUE) |>
#  st_as_sf(coords = c("long", "lat"), crs = map_crs)
  
# -----------create data frames of only specified source types-----------
#-------cement and lime manufacturing---------------------
cement_lime <- pscaa_sources |> filter(NaicsCode %in% c(327310, 327410)) |>
  geocode_addresses(use_multi_methods = TRUE)

cement_lime_sf <- st_as_sf(cement_lime, coords = c("long", "lat"), crs = map_crs)

#-------marijuana---------------------
marijuana_sources <- pscaa_sources |> filter(NaicsCode == 0) |>
  geocode_addresses(use_multi_methods = TRUE)

# remove rows with NA lat and long
marijuana_sources_valid <- drop_na(marijuana_sources, "lat")
marijuana_sources_sf <- st_as_sf(marijuana_sources_valid, coords = c("long", "lat"), crs = map_crs)

#-------food manufacturing---------------------
food <- pscaa_sources |> filter(between(NaicsCode, 311119, 312140), NaicsCode != 311920) |>
  geocode_addresses(use_multi_methods = TRUE)
food_sf <- st_as_sf(food, coords = c("long", "lat"), crs = map_crs)

#-------coffee---------------------
coffee <- pscaa_sources |> filter(NaicsCode == 311920) |>
  geocode_addresses(use_multi_methods = TRUE)
coffee_sf <- st_as_sf(coffee, coords = c("long", "lat"), crs = map_crs)

#-------airports---------------------
airports <- pscaa_sources |> filter(NaicsCode == 481111) |>
  geocode_addresses(use_multi_methods = TRUE)
airports_sf <- st_as_sf(airports, coords = c("long", "lat"), crs = map_crs)

#------sewage treatment facilities---------------------
sewage_sources <- pscaa_sources |> filter(NaicsCode %in% c(221320, 562991)) |>
  geocode_addresses(use_multi_methods = TRUE)

# Add coordinates for Snoqualmie Wastewater Treatment directly
sewage_sources$lat[sewage_sources$RegNumber == 18458] <- 47.54184319951141 
sewage_sources$long[sewage_sources$RegNumber == 18458] <- -121.83077388856636

# remove rows with NA lat and long
sewage_sources_valid <- drop_na(sewage_sources, "lat")
sewage_sources_sf <- st_as_sf(sewage_sources_valid, coords = c("long", "lat"), crs = map_crs)

#---------landfills------------------
landfill_sources <- pscaa_sources |> 
  filter(NaicsCode %in% c(562211, 562212, 562219)) |>
  geocode_addresses(use_multi_methods = TRUE)

# Add Puyallup landfill manually
landfill_sources$lat[landfill_sources$RegNumber == 17719] <- 47.19576 
landfill_sources$long[landfill_sources$RegNumber == 17719] <- -122.26914

landfill_sources_sf <- st_as_sf(drop_na(landfill_sources, "lat"), 
    coords = c("long", "lat"), crs = map_crs)

#-------spray paint---------------------
spray_paint_sources <- pscaa_sources |> filter(NaicsCode == 811121) |>
  geocode_addresses(use_multi_methods = TRUE)

# remove rows with NA lat and long
spray_paint_sources_valid <- drop_na(spray_paint_sources, "lat")
spray_paint_sources_sf <- st_as_sf(spray_paint_sources_valid, coords = c("long", "lat"), crs = map_crs)

#-------composting---------------------
compost_sources <- pscaa_sources |> filter(NaicsCode == 325314) |>
  geocode_addresses(use_multi_methods = TRUE)
compost_sources_sf <- st_as_sf(compost_sources, coords = c("long", "lat"), crs = map_crs)

#-------power plants---------------------
power_plant_sources <- pscaa_sources |> 
    filter(NaicsCode %in% c(221112, 221117)) |>
    geocode_addresses(use_multi_methods = TRUE)
power_plant_sources_sf <- st_as_sf(power_plant_sources, coords = c("long", "lat"), crs = map_crs)

#-------crematories---------------------
crematory_sources <- pscaa_sources |> 
    filter(NaicsCode %in% c(812210, 812220, 812910)) |>
    geocode_addresses(use_multi_methods = TRUE)

# remove rows with NA lat and long
crematory_sources_valid <- drop_na(crematory_sources, "lat")
crematory_sources_sf <- st_as_sf(crematory_sources_valid, coords = c("long", "lat"), crs = map_crs)

#-------gas stations---------------------
gas_stations <- pscaa_sources |> filter(IsGasStation == TRUE) |>
  geocode_addresses(use_multi_methods = TRUE)
  
# add Seabeck Chevron
gas_stations$lat[gas_stations$RegNumber == "10300G"] <- 47.635420186367774
gas_stations$long[gas_stations$RegNumber == "10300G"] <- -122.769692490843
# add Lake Stevens Chevron
gas_stations$lat[gas_stations$RegNumber == "25037G"] <- 48.00411865069853
gas_stations$long[gas_stations$RegNumber == "25037G"] <- -122.10598472981444
# add DOT Mullinex maintenance site 
gas_stations$lat[gas_stations$RegNumber == "11486G"] <- 47.47355271366835
gas_stations$long[gas_stations$RegNumber == "11486G"] <- -122.62235944334643

gas_stations$PotentialContaminants <- "VOCs"
gas_stations$PotentialConcerns <- "toxics"
  
# remove rows with NA lat and long
gas_stations_valid <- drop_na(gas_stations, "lat")
gas_stations_sf <- st_as_sf(gas_stations_valid, coords = c("long", "lat"), crs = map_crs)

#-------general manufacturing---------------------
general_manuf_sources <- pscaa_sources |> 
    filter(between(NaicsCode, 314999, 339999), 
            !NaicsCode %in% c(321113, 324110, 324121, 324122, 327310, 327410))  |>
  geocode_addresses(use_multi_methods = TRUE)
  
# add Jensen Precast manually 
general_manuf_sources$lat[general_manuf_sources$RegNumber == 29424] <- 47.08572693469981
general_manuf_sources$long[general_manuf_sources$RegNumber == 29424] <- -122.3566978574208
# add Cascade Corp manually  
general_manuf_sources$lat[general_manuf_sources$RegNumber == 28988] <- 47.80359957257906
general_manuf_sources$long[general_manuf_sources$RegNumber == 28988] <- -122.11498658011025
# add Inventech Marine Solutions manually
general_manuf_sources$lat[general_manuf_sources$RegNumber == 30542] <- 47.494207
general_manuf_sources$long[general_manuf_sources$RegNumber == 30542] <- -122.769276

# remove rows with NA lat and long
general_manuf_sources_valid <- drop_na(general_manuf_sources, "lat")
general_manuf_sources_sf <- st_as_sf(general_manuf_sources_valid, coords = c("long", "lat"), crs = map_crs)

#-----petroleum refinery-------------
petro_refinery_sources <- pscaa_sources |> filter(NaicsCode == 324110) |>
  geocode_addresses(use_multi_methods = TRUE)

# remove rows with NA lat and long
petro_refinery_sources_valid <- drop_na(petro_refinery_sources, "lat")
petro_refinery_sources_sf <- st_as_sf(petro_refinery_sources_valid, coords = c("long", "lat"), crs = map_crs)

#-----asphalt manufacturing-------------
asphalt_sources <- pscaa_sources |> 
  filter(between(NaicsCode, 324121, 324122)) |>
  geocode_addresses(use_multi_methods = TRUE)

# remove rows with NA lat and long
asphalt_sources_valid <- drop_na(asphalt_sources, "lat")
asphalt_sources_sf <- st_as_sf(asphalt_sources_valid, coords = c("long", "lat"), crs = map_crs)

#-------sawmills---------------------
sawmill_sources <- pscaa_sources |> filter(NaicsCode == 321113) |>
  geocode_addresses(use_multi_methods = TRUE)

# remove rows with NA lat and long
sawmill_sources_valid <- drop_na(sawmill_sources, "lat")
sawmill_sources_sf <- st_as_sf(sawmill_sources_valid, coords = c("long", "lat"), crs = map_crs)

#------output to RDS to use in other R scripts-----------
pollutant_list <- list(sawmill = sawmill_sources_sf, asphalt = asphalt_sources_sf,
    petro = petro_refinery_sources_sf, gen_manuf = general_manuf_sources_sf, 
    gas_stations = gas_stations_sf, crematory = crematory_sources_sf, 
    power_plant = power_plant_sources_sf, compost = compost_sources_sf, 
    spray_paint = spray_paint_sources_sf, landfill = landfill_sources_sf, 
    sewage = sewage_sources_sf, airports = airports_sf, coffee = coffee_sf, 
    food = food_sf, marijuana = marijuana_sources_sf, cement_lime = cement_lime_sf)
saveRDS(pollutant_list, "pollutant_data.rds")
  
return(pollutant_list)
 
}

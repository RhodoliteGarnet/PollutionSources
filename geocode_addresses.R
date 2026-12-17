# A function to geocode addresses from a given input dataframe

geocode_addresses <- function(input_data, use_multi_methods = FALSE) {

# Use any combination of the following arguments to specify your addresses: 
# street, city, state, county, postalcode, and country.
# additional census parameters: full_results = TRUE, api_options = list(census_return_type = 'geographies')
census_matches <- input_data |>
  geocode(
    street = CleanStreet, 
    city = SourceCity, 
    postalcode = SourceZip, 
#    state = State,
    method = "census", 
    full_results = TRUE)

# filter NA address results to re-run using Open Street Map
no_match <- census_matches |>
  filter(is.na(lat))
if (use_multi_methods == TRUE & nrow(no_match) > 0){
    osm_matches <- no_match |> 
      geocode(
        street = CleanStreet, 
        city = SourceCity, 
        postalcode = SourceZip, 
    #    state = State, 
        method = "osm")
    #    full_results = TRUE)    optional

    for (i in 1:nrow(osm_matches)){
      census_matches$lat[census_matches$RegNumber == osm_matches$RegNumber[i]] = osm_matches$lat...30[i]
      census_matches$long[census_matches$RegNumber == osm_matches$RegNumber[i]] = osm_matches$long...31[i]
    }
  }
  return(census_matches)
}
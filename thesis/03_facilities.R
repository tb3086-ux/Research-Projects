library(tidyverse)
library(sf)         
library(tigris) 

#Load the data
fac <- read_csv("data/raw/Facilities_Database_20261215.csv")

nrow(fac)
names(fac)
table(fac$facgroup)

#Narrow down to only libraries
libs <- filter(fac, facgroup == "LIBRARIES")                    # 254
libs <- filter(libs, facsubgrp == "PUBLIC LIBRARIES")           # 227
libs <- filter(libs, overabbrev == "NYPL" | overabbrev == "QPL" | overabbrev == "BPL")  

#checks
nrow(libs) #should show 226
sum(is.na(libs$latitude)|is.na(libs$longitude)) #find missing data, should show 0
libs |> count(facname, address) |> filter(n > 1)


#UPDATING TO 2012 LOCATIONS
#Used AI to code this entire piece. Basically found all of the locations that changed and created a CSV. Now will cross-reference the two CSVs and drop / replace with the correct infos.
#print the addresses to check them 
libs |>
  select(overabbrev, facname, address) |>
  arrange(overabbrev, facname) |>
  print(n = Inf)

corrections <- read_csv("data/raw/library_corrections.csv")

# Drop the 14 confirmed drops
drop_names <- corrections$facname[corrections$action == "drop"]
libs <- filter(libs, !(facname %in% drop_names))
nrow(libs)  # should be 212

# Move the two pop-ups back to their 2012 locations
moves <- filter(corrections, action == "relocate")
for (i in 1:nrow(moves)) {
  row <- libs$facname == moves$facname[i]
  libs$latitude[row]  <- moves$old_latitude[i]
  libs$longitude[row] <- moves$old_longitude[i]
}

# Checks
libs |> filter(str_detect(facname, "POP-UP")) |> select(facname, latitude, longitude)
sum(is.na(libs$latitude) | is.na(libs$longitude))   # should be 0

# Turn the libraries into map points
libs_sf <- st_as_sf(libs, coords = c("longitude", "latitude"), crs = 4326)

# Tract outlines for the background (same as in the flood script)
tracts <- tracts(state = "NY",
                 county = c("New York", "Kings", "Queens", "Bronx", "Richmond"),
                 year = 2010)

plot(st_geometry(tracts), border = "grey90")
plot(st_geometry(libs_sf), col = "red", pch = 19, cex = 0.5, add = TRUE)


## MEASURING DISTANCE TO TRACT
# --- Step 1: same meter grid for both ---
libs_m <- st_transform(libs_sf, 32118)

tracts_m <- st_transform(tracts, 32118)
tracts_m <- rename(tracts_m, GEOID = GEOID10)
tracts_m <- select(tracts_m, GEOID)

# --- Step 2: one point inside each tract ---
tract_pts <- st_point_on_surface(tracts_m)

# --- Step 3: nearest library, and the distance to it ---
nearest <- st_nearest_feature(tract_pts, libs_m)          # which library is closest
dist_m  <- st_distance(tract_pts, libs_m[nearest, ], by_element = TRUE)

# --- Step 4: put it in a table ---
tract_lib <- st_drop_geometry(tract_pts)
tract_lib$nearest_lib <- libs_m$facname[nearest]
tract_lib$dist_lib_km <- as.numeric(dist_m) / 1000      # meters to km

# --- Checks ---
nrow(tract_lib)                  # should be 2168
summary(tract_lib$dist_lib_km)


## DISTANCE WITHIN MY SAMPLE
# Step 1: load the flood flags (GEOID as text so it matches)
tract_flood <- read_csv("data/clean/tract_flood.csv",
                        col_types = cols(GEOID = col_character()))

# Step 2: load the poverty sample
pov_change <- read_csv("data/clean/pov_change.csv",
                       col_types = cols(GEOID = col_character()))

# Step 3: keep only tracts in the poverty sample
check <- filter(tract_lib, GEOID %in% pov_change$GEOID)
nrow(check)   # should be 2088

# Step 4: keep just the ID and flag from the flood table
flood_flags <- select(tract_flood, GEOID, flooded)

# Step 5: attach the flood flag to each tract
check <- left_join(check, flood_flags, by = "GEOID")
nrow(check)               # still 2088
check |> count(flooded)   # should be 258 TRUE, 1830 FALSE

# Step 6: split into flooded and dry
flooded_tracts <- filter(check, flooded == TRUE)
dry_tracts     <- filter(check, flooded == FALSE)

# Step 7: compare distances
summary(flooded_tracts$dist_lib_km)
summary(dry_tracts$dist_lib_km)

#Interpretation of the above: pretty siimilar variation with flooded tracts being slightly further from libraries overall
far_flooded <- filter(flooded_tracts, dist_lib_km > 1.1)
nrow(far_flooded)                          # about 65 (the top quarter)
table(substr(far_flooded$GEOID, 3, 5))     # county code = borough

#No single borough dominates. Queens, Brooklyn and Staten Island each contribute about a quarter. 
#The "far from a library" result won't rest on one place, and with borough fixed effects the model compares near and far flooded tracts within each borough, which this spread supports.

#Print results
write_csv(tract_lib, "data/clean/tract_library_distance.csv")


## BUILDING AN EMERGENCY SERVICES VARIABLE
# Tbd if I will use

fire_check <- filter(fac, str_detect(facgroup, "EMERG"))
nrow(fire_check)   # should be 285

fire_check |> count(facsubgrp, factype, overabbrev)

#Keep only the firehouses of these
fire <- filter(fire_check, factype == "FIREHOUSE")

#checks
nrow(fire)
fire |> count(facname, address) |> filter(n>1)
sum(is.na(fire$longitude) | is.na(fire$latitude))
range(fire$longitude)
range(fire$latitude)


## MEASURING DISTANCE TO TRACT FOR FIREHOUSES (same code as lib, replaced with fire)
#turn fire stations into map points
fire_sf <- st_as_sf(fire, coords = c("longitude", "latitude"), crs = 4326)

# --- Step 1: same meter grid for both & edit the GEOID name
fire_m <- st_transform(fire_sf, 32118)

tracts_m <- st_transform(tracts, 32118)
tracts_m <- rename(tracts_m, GEOID = GEOID10)
tracts_m <- select(tracts_m, GEOID)

# --- Step 2: one point inside each tract ---
tract_pts <- st_point_on_surface(tracts_m)

# --- Step 3: nearest firehouse, and the distance to it ---
nearest_fire <- st_nearest_feature(tract_pts, fire_m)
dist_fire_m  <- st_distance(tract_pts, fire_m[nearest_fire, ], by_element = TRUE)

# --- Step 4: put it in a table ---
tract_fire <- st_drop_geometry(tract_pts)
tract_fire$nearest_fire <- fire_m$facname[nearest_fire]
tract_fire$dist_fire_km <- as.numeric(dist_fire_m) / 1000      # meters to km

# --- Check ---
summary(tract_fire$dist_fire_km)    # median should be about 0.674
head(tract_fire$nearest_fire)       # should be firehouse names


## VISUALIZATIONS

# Same tract order in both tables?
all(tract_lib$GEOID == tract_fire$GEOID)   # should be TRUE

# How closely do the two distances move together?
cor(tract_lib$dist_lib_km, tract_fire$dist_fire_km)

# How many tracts have exactly the same distance to both?
sum(tract_lib$dist_lib_km == tract_fire$dist_fire_km)   # should be about 0


##CSVs
write_csv(tract_lib,  "data/clean/tract_library_distance.csv")
write_csv(tract_fire, "data/clean/tract_fire_distance.csv")


##MAKING A MAP FOR FUN
flood_tracts <- left_join(tracts_m, select(tract_flood, GEOID, flooded), by = "GEOID")

ggplot() +
    geom_sf(data = flood_tracts, aes(fill = flooded), color = NA) +
    geom_sf(data = fire_m, color="red", size=1.2) +
    geom_sf(data = libs_m, color="black", size=1.2)

ggsave("output/flood libraries firehouses.png", width = 9, height = 9, dpi = 300)

##other
# Which tract is each library in?
libs_in_tracts <- st_join(libs_m, flood_tracts)

# How many libraries are in flooded vs. dry tracts?
table(libs_in_tracts$flooded)



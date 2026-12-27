#install.packages("sf")
#install.packages("tigris")

library(tidyverse)   # data cleaning (filter, mutate, joins)
library(sf)          # working with maps and shapes
library(tigris)      # downloading Census tract boundaries

# DOWNLOAD MAPS
options(tigris_use_cache = TRUE) # makes it so you dont have to redownload each time

tracts <- tracts(
  state = "NY",
  county = c("New York", "Kings", "Queens", "Bronx", "Richmond"),
  year = 2010
)

#open the data in the folder Theis > data > raw
flood <- st_read("data/raw/Sandy_Inundation_Zone_20261215.geojson")

#checks
nrow(tracts)
names(tracts)
nrow(flood)
st_crs(tracts)$input
st_crs(flood)$input


#some issues to note: two different coordinate systems NAD83 for the tracts and WGS 84 for the flood zone. Need to prepare the maps as a projection to fix this
# Will need to rename the GEOID column, which here is called GEOID10
# Need to merge the flood zone into a single shape, if not overlaps will cause the flooded areas to be counted twice
#Before proceeding, I used AI to come up with a bunch of other checks that will inform my next steps.

# 1. What's in the flood file besides shapes?
names(flood)
head(flood)

# 2. What kinds of shapes are they?
table(st_geometry_type(flood))

# 3. Are any shapes broken or empty?
sum(!st_is_valid(flood))
sum(st_is_empty(flood))
sum(!st_is_valid(tracts))

# 4. Does the flood zone cover the right place?
st_bbox(flood)

# 5. Are there tracts with zero land area?
sum(tracts$ALAND10 == 0)

table(flood$status)
table(flood$comments)
table(flood$verified)

#run the plot and save it
plot(st_geometry(flood), col = "blue", border = NA)
dir.create("output", showWarnings = FALSE)   # created output for all figures

png("output/flood zones.png")
plot(st_geometry(flood), col = "blue", border = NA)

dev.off() #dev.off finalizes a png so it wont change or update anymore


#PREPARE THE MAPS

# Prepare tract maps

# Convert to meters (EPSG:32118 = NY Long Island, in meters)
tracts_m <- st_transform(tracts, 32118)

# Rename the ID column to match the poverty data
tracts_m <- rename(tracts_m, GEOID = GEOID10)

# Keep only the columns we need (geometry stays automatically)
tracts_m <- select(tracts_m, GEOID, ALAND10)

# Checks
st_crs(tracts_m)$input   # should say EPSG:32118
names(tracts_m)          # should be GEOID, ALAND10, geometry


# Prepare flood map

# Convert to meters, same system as the tracts
flood_m <- st_transform(flood, 32118)

# Step 2: repair the broken shapes
flood_m <- st_make_valid(flood_m)
sum(!st_is_valid(flood_m))   # should be 0

# Step 3: merge the 492 pieces into one shape (may take a minute)
flood_m <- st_union(flood_m)
length(flood_m)              # should be 1

# Check
st_crs(flood_m)$input        # should say EPSG:32118

#This step made three changes to each map (tracts map & flood map)
#I turned the coordinates into meters which is more specific
#I renamed the GEOID away from GEOID10 and dropped uneeded columns from tracts to just have the IDs, shapes, and land area
# for the flood map i changed the coordinates too, I repaired the broken shapes with the make_valid & merged them into one shape with st_union

#I checked that my code works
st_area(flood_m) / 1e6   # in square kilometers
flood_valid <- st_make_valid(st_transform(flood, 32118))
sum(st_area(flood_valid)) / 1e6   # total area BEFORE merging
#It turns out that they were the same before and after so the overlapping piece was not a worry

plot(st_geometry(tracts_m), border = "grey")
plot(flood_m, col = rgb(0, 0, 1, 0.5), border = NA, add = TRUE)

#OVERLAY
# Cut each tract down to its flooded part
flooded_parts <- st_intersection(tracts_m, flood_m)
nrow(flooded_parts)   # how many tracts touch the flood zone? = 537

#Measure each flooded piece (square meters)
flooded_parts$flood_area <- as.numeric(st_area(flooded_parts))
names(flooded_parts) #I only kept GEOID and flood_area

#Keep just the numbers
flooded_parts <- st_drop_geometry(flooded_parts)
flooded_parts <- select(flooded_parts, GEOID, flood_area)
nrow(flooded_parts) #confirm that it is 537

#attach all tracts to a non-flooded tract
tract_flood <- st_drop_geometry(tracts_m)
tract_flood <- left_join(tract_flood, flooded_parts, by = "GEOID")
tract_flood$flood_area <- replace_na(tract_flood$flood_area, 0)
flooded_parts |> count(GEOID) |> filter(n > 1) #this check should return 0 rows to make sure we only have one row per tract

#Calculate the flooded share of land
tract_flood$flood_share <- tract_flood$flood_area / tract_flood$ALAND10
sum(flooded_parts$flood_area) / 1e6 #gives 120.6885 - this is just below our 121 so good. About 99% of flooding occurred within tracts. the 1% is probably on the coastlines, beaches etc

#other quick checks
class(flooded_parts) #checks that it is a dataframe
summary(tract_flood$flood_share)

#Address five tracts over 100%
tract_flood |>
  filter(flood_share > 1 | is.na(flood_share)) |>
  select(GEOID, ALAND10, flood_area, flood_share)

# Zero-land (water-only) tracts: share can't be calculated, so set to NA
tract_flood$flood_share[tract_flood$ALAND10 == 0] <- NA

# Cap shares at 1 (100% flooded)
tract_flood$flood_share <- pmin(tract_flood$flood_share, 1)

#rerun Checks
summary(tract_flood$flood_share)                  # max should now be 1, no Inf
sum(tract_flood$flood_share > 1, na.rm = TRUE)    # should be 0

# LOAD THE POVERTY INFO
pov_change <- read_csv("data/clean/pov_change.csv",
                       col_types = cols(GEOID = col_character()))

# Are the 4 over-100% tracts real neighborhoods in the sample?
c("36047033000", "36047035601", "36081091601", "36081097204") %in% pov_change$GEOID

# Flood data for sample tracts only
sample_flood <- filter(tract_flood, GEOID %in% pov_change$GEOID)
nrow(sample_flood)   # should be 2088

# How many tracts at each cutoff?
sum(sample_flood$flood_share > 0,     na.rm = TRUE)   # should be 495
sum(sample_flood$flood_share >= 0.05, na.rm = TRUE) #shoudl be 365
sum(sample_flood$flood_share >= 0.10, na.rm = TRUE)  #should be 302
sum(sample_flood$flood_share >= 0.15, na.rm = TRUE)   # main at 15% ; 258
sum(sample_flood$flood_share >= 0.25, na.rm = TRUE) # should be 190
sum(sample_flood$flood_share >= 0.50, na.rm = TRUE) # should be 120

#CREATE THE FLOOD FLAG
# TRUE if at least 15% of the tract's land flooded (main definition)
# NA for the 4 water-only tracts (no land, so no share)
tract_flood$flooded <- tract_flood$flood_share >= 0.15
tract_flood |> count(flooded) #I have 282 TRUE and 4 NA

#Cross-verify within the poverty sample
sample_flood <- filter(tract_flood, GEOID %in% pov_change$GEOID)
sample_flood |> count(flooded) #I have 258 TRUE and 1830 FALSE which add up correctly. Note: these don't perfectly align because the poverty drops tracts
#This works still because in the analysis my tracts will 'look up' their own flood value. the ones extra wont get counted.

#Since I filtered out three tracts due to their post-2015 population drop, I checked whether any of them flooded. One did, but I can note it as a limitation.
tract_flood |>
  filter(GEOID %in% c("36005033400", "36047028501", "36081019900")) |>
  select(GEOID, flood_share, flooded)

#SUMMARY
write_csv(tract_flood, "data/clean/tract_flood.csv")

# Attach the flag to the tract shapes
flood_map$group <- ifelse(!(flood_map$GEOID %in% pov_change$GEOID), "Not in sample",
                   ifelse(flood_map$flooded, "Flooded", "Not flooded"))

ggplot(flood_map) +
  geom_sf(aes(fill = group), color = NA) +
  scale_fill_manual(values = c("Flooded" = "steelblue",
                               "Not flooded" = "grey85",
                               "Not in sample" = "white")) +
  labs(title = "Study tracts flooded by Hurricane Sandy (>= 15% of land)",
       subtitle = "258 flooded vs. 1,830 not flooded; tracts with < 500 residents excluded",
       fill = NULL) +
  theme_void()

ggsave("output/flooded tracts sample.png", width = 8, height = 8, dpi = 300)
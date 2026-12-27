#load packages: tidycensus helps download census data into R, tidyverse is a collection of many R packages

library(tidycensus)
library(tidyverse)

## Step 1: retrieving and cleaning the 2010 data ##

#Get 2010 poverty data for NYC boroughs by census tract using ACS
pov2010 <- get_acs(
    geography = "tract",
    state = "NY",
    county = c("Bronx", "Kings", "Queens", "New York", "Richmond"),
    variables = c(total = "B17001_001", below = "B17001_002"),
    year = 2010,
    survey = "acs5",
    output = "wide" # wide puts each variable in their own set of columns
)

#data checks - row should be 2168
nrow(pov2010)
dim(pov2010) # gives number of rows AND columns
names(pov2010)
pov2010 |> filter(totalE == 0) #tells us which and how many tracts have a population below 0
colSums(is.na(pov2010)) # checks for missing values
head(pov2010) # shows first six rows

#Use mutate to add in column that gives the margin of error of each column
pov2010 <- pov2010 |>
    mutate(
        pov_rate = belowE / totalE * 100,
        pov_rate_moe = moe_prop(belowE, totalE, belowM, totalM) * 100
    )

head(pov2010)

#filter the totalE
pov2010 |> filter(totalE < 500) |> 
nrow()

#summarize the data
summary(pov2010$pov_rate)
summary(pov2010$pov_rate_moe)

#arrange the data in descending by margin of error
pov2010 |> arrange(desc(pov_rate_moe)) |> 
head()

#Make a table with the cleaned data, keeping only population above 500
pov2010_clean <- data.frame(
    pov2010 |>filter(totalE >= 500) #this is called a pipe
)

nrow(pov2010_clean) #checks should be 2091 rows
summary(pov2010_clean$pov_rate)
summary(pov2010_clean$pov_rate_moe)

#from the above, did a check trying to isolate the messiest errors
pov2010_clean |> arrange(desc(pov_rate_moe)) |> head()

#added to the table with cleaned data, this time adding in a flag for unreliable tracts
pov2010_clean <- pov2010_clean |>
  mutate(unreliable = pov_rate_moe > 20)

# more checks
pov2010_clean |> count(unreliable)
mean(pov2010_clean$unreliable)

## Step 2: retrieving and cleaning the 2019 data ##
pov2019 <- get_acs(
    geography = "tract",
    state = "NY",
    county = c("Bronx", "Kings", "Queens", "New York", "Richmond"),
    variables = c(total = "B17001_001", below = "B17001_002"),
    year = 2019,
    survey = "acs5",
    output = "wide" # wide puts each variable in their own set of columns
)

#data checks - row should be 2168 too
nrow(pov2019)
dim(pov2019) # gives number of rows AND columns
names(pov2019)
pov2019 |> filter(totalE == 0) #tells us which and how many tracts have a population below 0
colSums(is.na(pov2019)) # checks for missing values
head(pov2019) # shows first six rows

#I got rows are 2167 so
# In 2010 but not in 2019
anti_join(pov2010, pov2019, by = "GEOID")

# In 2019 but not in 2010
anti_join(pov2019, pov2010, by = "GEOID")

#I saw that the tract that was removed only had 0 people, so i t would have been filtered out anyway in the next step. 

#Use mutate to add in column that gives the margin of error of each column
pov2019 <- pov2019 |>
    mutate(
        pov_rate = belowE / totalE * 100,
        pov_rate_moe = moe_prop(belowE, totalE, belowM, totalM) * 100
    )

head(pov2019)

#arrange the data in descending by margin of error
pov2019 |> arrange(desc(pov_rate_moe)) |> 
head()

#Make a table with the cleaned data, keeping only population above 500
pov2019_clean <- data.frame(
    pov2019 |>filter(totalE >= 500) #this is called a pipe
)

nrow(pov2019_clean) #checks should be 2091 rows
summary(pov2019_clean$pov_rate)
summary(pov2019_clean$pov_rate_moe)

#from the above, did a check trying to isolate the messiest errors
pov2019_clean |> arrange(desc(pov_rate_moe)) |> head()

#added to the table with cleaned data, this time adding in a flag for unreliable tracts
pov2019_clean <- pov2019_clean |>
  mutate(unreliable = pov_rate_moe > 20)

# more checks
pov2019_clean |> count(unreliable)
mean(pov2019_clean$unreliable)

#final comparisons and checks - suspected that the MOE measurement differences mattered but didnt
pov2010_clean |> filter(belowE == 0) |> nrow()
pov2019_clean |> filter(belowE == 0) |> nrow()

pov2010_clean |>
  filter(belowE == 0) |>
  select(NAME, totalE, pov_rate_moe, unreliable)

  ## MERGE THE TABLES ##

#Before merging, need to check that there are no unmatched rows and that each GEOID is unique
#doing the unmatched rows
anti_join(pov2010_clean, pov2019_clean, by = "GEOID") |> nrow()
anti_join(pov2019_clean, pov2010_clean, by = "GEOID") |> nrow()

#figuring out which ones are and why: these are three tracts whose populations dropped below 500
#in other words, the tracts near the threshold appear in one year only. I isolated their GEOIDs here so they dont get lost in the data after the merge.
anti_join(pov2010_clean, pov2019_clean, by = "GEOID") |>
  select(GEOID, NAME, totalE)

pov2019 |>
  filter(GEOID %in% c("36005033400", "36047028501", "36081019900")) |>
  select(GEOID, NAME, totalE)

# Result: 3 tracts only in 2010 fell below 500 by 2019, e.g. Bronx 334: 889 -> 15, 4 only in 2019.
# Expected merged rows: 2091 - 3 = 2092 - 4 = 2088.

#Uniqueness checks to make sure each GEOID only appears once
pov2010_clean |> count(GEOID) |> filter(n > 1)
pov2019_clean |> count(GEOID) |> filter(n > 1)


#Actual merge of tracts over 500 people in BOTH cases (drop the edge cases)

#keeps only the columns we are interested in between the two datasets
p10 <- pov2010_clean |>
  select(GEOID, NAME, pov_rate, pov_rate_moe, unreliable)

p19 <- pov2019_clean |>
  select(GEOID, pov_rate, pov_rate_moe, unreliable)

#creates a join table
pov_change <- inner_join(p10, p19, by = "GEOID", suffix = c("_2010", "_2019"))
#I use hte suffix filters because my tables are already called nearly the same the "pov"

#checks
nrow(pov_change)   # want 2088
names(pov_change) #want the ones listed above

#create the change variable = difference between 2019 and 2010
pov_change <- pov_change |>
    mutate(
        d_pov = pov_rate_2019 - pov_rate_2010,
        unreliable_any = unreliable_2019 | unreliable_2010
    )

#checks
pov_change |> count(unreliable_any)
summary(pov_change$d_pov)
sd(pov_change$d_pov)

#
pov_change |> arrange(d_pov) |> head()        # biggest drops
pov_change |> arrange(desc(d_pov)) |> head()  # biggest rises

##SAVE THE WORK
dir.create("data/clean", recursive = TRUE)
write_csv(pov_change, "data/clean/pov_change.csv")
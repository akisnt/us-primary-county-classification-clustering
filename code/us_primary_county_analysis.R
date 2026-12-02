getwd()

# We load the dataset into R, to run the Descriptive Analysis and EDA.
# But since the file is a xlsx file and not a csv, we use the readxl package.
install.packages("readxl")
library(readxl)

# We seperate the two datasets for the two different sheets available in the file
# (The third sheet "dictionary" is only a dictionary of the different variables,
# and therefore is not important for our project).
county_facts <- read_excel("data/raw/county_facts_and_votes_2016.xlsx", sheet = "county_facts")
votes <- read_excel("data/raw/county_facts_and_votes_2016.xlsx", sheet = "votes")

# We notice that there are may different candidates in the dataset,
# but we only care about Trump and so we remove all the others.
unique(votes$candidate)
trump_votes <- votes[votes$candidate == "Donald Trump", ]

# Since we want to to classify whether Trump got more than 50% of the votes,
# we create a column with 0's and 1's: 1 if franction_votes > 0.5, and 0 if franction_votes < 0.5.
trump_votes$trump_majority <- ifelse(trump_votes$fraction_votes > 0.5, 1, 0)

# We observe that there are 9 duplicated rows in the fips column, in the country_facts
# dataset.
sum(duplicated(trump_votes$fips))

# We check if that pattern can be observed in the county_facts dataset, but there 
# are no NA's and no duplicated values.
sum(is.na(county_facts$fips))
sum(duplicated(county_facts$fips))

# In the trump_votes dataset, we see which counties have NA's in the fips column.
# As it seems all are in the New Hampshire.
trump_votes[is.na(trump_votes$fips), "county"]

# In the county_facts dataset, we see what are the fip codes for the NH counties.
county_facts[!is.na(county_facts$state_abbreviation) & county_facts$state_abbreviation == "NH", c("fips", "area_name")]

# We mannually replace the NA's with the corrected county fip codes.
nh_fips <- c(33001, 33003, 33005, 33007, 33009, 33011, 33013, 33015, 33017, 33019)

trump_votes$fips[is.na(trump_votes$fips)] <- nh_fips

# We do the final check.
sum(is.na(trump_votes$fips))
trump_votes[trump_votes$state_abbreviation == "NH", c("county", "fips")]

# After taking a look at our data we notice that some fips are not the same between
# the datasets votes and county_facts. In fact there are some counties in the votes dataset that are actually
# towns and are using a different fip from the county_facts dataset. Those towns have a fip
# of over 90000000, and so we take a look to see what states have this issue.
unique(trump_votes[trump_votes$fips > 90000000, "state_abbreviation"])

# --------------- First one: Connecticut (CT).
# CT: Here we found a CSV online that contains all the different towns in Connecticut
# and their counties. The reason behind this is to change the votes dataset in the
# connecticut state to show not the towns but the counties that they belong to
# so that we match the dataset with the dataset county_facts. But in order to do that
# we need to recalculate the Trump votes and the Republican vote fractions for the Counties.  
ct_crosswalk <- read.csv("data/crosswalks/ct-town-county-fips-list.csv")
head(ct_crosswalk)
colnames(ct_crosswalk)

# In order to apply this change, we take from the votes dataset all the votes in the state CT,
# and all votes that were made for Republicans and we create a table called ct_rep.
# Then we merge ct_rep with the ct_crosswalk in order to connect each town to it's
# respective County.
ct_rep <- votes[votes$state_abbreviation == "CT" & votes$party == "Republican", ]
ct_rep2 <- merge(ct_rep, ct_crosswalk[, c("Town", "County")], by.x = "county", by.y = "Town")

# Then we aggregate the Trump votes per County.
ct_trump_county <- aggregate(votes ~ County, 
                             data = ct_rep2[ct_rep2$candidate == "Donald Trump", ], FUN = sum)
names(ct_trump_county)[2] <- "trump_votes"

# Then we aggregate the total Republican votes per County.
ct_total_county <- aggregate(votes ~ County, data = ct_rep2, FUN = sum)
names(ct_total_county)[2] <- "total_rep_votes"

# Finally we merge and we calculate the fraction.
ct_final <- merge(ct_trump_county, ct_total_county, by = "County")
ct_final$fraction_votes <- ct_final$trump_votes / ct_final$total_rep_votes
ct_final$trump_majority <- ifelse(ct_final$fraction_votes > 0.5, 1, 0)

# Next we take the Counties fips from the country_facts datasets.
ct_fips <- county_facts[!is.na(county_facts$state_abbreviation) & 
                          county_facts$state_abbreviation == "CT", c("fips", "area_name")]

# We remove the " County" from the names to match the other values in the column. 
ct_fips$area_name <- gsub(" County", "", ct_fips$area_name)

# Finally we merge the ct_final with each fip.
ct_final <- merge(ct_final, ct_fips, by.x = "County", by.y = "area_name")

# We make the same columns as the trump_votes dataset.
ct_final_clean <- data.frame(state = "Connecticut", state_abbreviation = "CT",
                             county = ct_final$County, fips = ct_final$fips, party = "Republican",
                             candidate = "Donald Trump", votes = ct_final$trump_votes, fraction_votes = ct_final$fraction_votes,
                             trump_majority = ct_final$trump_majority)

# We remove all the CT values from the trump_votes dataset so that we can add the new ones.
trump_votes <- trump_votes[trump_votes$state_abbreviation != "CT", ]

# We add the new ones.
trump_votes <- rbind(trump_votes, ct_final_clean)

# And we sort by state.
trump_votes <- trump_votes[order(trump_votes$state), ]

# --------------------- Now we move to Illinois (IL).
# Now that we are done with Connecticut we move to IL, in which we observe that
# Chicago and Cook Suburbs again have different fips from the county_facts dataset
# and therefore we'll try to correct it. After a Google search, it is noticed that 
# Chicago and Cook Suburbs belong in the Cook County which has a fip of 17031.
trump_votes[trump_votes$state_abbreviation == "IL" & 
              trump_votes$fips > 90000000, c("county", "fips")]

# Now we take a look at how many votes the republicans got and Trump in the elections,
# in Chicago and Cook Suburbs
votes[votes$state_abbreviation == "IL" & votes$fips > 90000000, c("county", "candidate", "votes")]

# Total Republican votes for Cook County
cook_rep_total <- 32858 + 21654 + 10466 + 17737 +  # Chicago
  91520 + 53481 + 21000 + 50667 # Cook Suburbs

# Trump votes for Cook County  
cook_trump <- 32858 + 91520

# Fraction
cook_fraction <- cook_trump / cook_rep_total

# Remove the two rows from the dataset.
trump_votes <- trump_votes[!(trump_votes$state_abbreviation == "IL" & 
                               trump_votes$fips > 90000000), ]

# We create a new row for Cook County
cook_row <- data.frame(state = "Illinois", state_abbreviation = "IL", county = "Cook",
                       fips = 17031, party = "Republican", candidate = "Donald Trump", votes = cook_trump,
                       fraction_votes = cook_fraction, trump_majority = ifelse(cook_fraction > 0.5, 1, 0))

# We add the row to trump_votes
trump_votes <- rbind(trump_votes, cook_row)

# ------------------- We continue with Massachusets (MA).
# Now that we are done with Cook County we move to Massachusets. We apply the same
# logic here as we did with Connecticut. We found a CSV file online that contains,
# all the towns in Massachusets and their respective counties. 
ma_crosswalk <- read.csv("data/crosswalks/list-cities-massachusetts-178j.csv")
head(ma_crosswalk)

# We remove the first row.
ma_crosswalk <- ma_crosswalk[-1, ]

# We keep only the columns we need.
ma_crosswalk <- ma_crosswalk[, c("Name", "County")]

# MA Republican votes
ma_rep <- votes[votes$state_abbreviation == "MA" & votes$party == "Republican", ]

# Merge with ma_crosswalk
ma_rep2 <- merge(ma_rep, ma_crosswalk, by.x = "county", by.y = "Name")

# We see that one row is missing
nrow(ma_rep2)

# Towns that exist in trump_votes but not in ma_crosswalk.
setdiff(trump_votes[trump_votes$state_abbreviation == "MA", "county"]$county,
        ma_crosswalk$Name)

# We sse how Manchester is named in ma_crosswalk
ma_crosswalk[grep("Manchester", ma_crosswalk$Name), ]

# We change the original name to Manchester-by-the-Sea
trump_votes$county[trump_votes$state_abbreviation == "MA" & 
                     trump_votes$county == "Manchester"] <- "Manchester-by-the-Sea"

# We apply the same logic as the Connecticut state
ma_rep <- votes[votes$state_abbreviation == "MA" & votes$party == "Republican", ]
ma_rep$county[ma_rep$county == "Manchester"] <- "Manchester-by-the-Sea"

ma_rep2 <- merge(ma_rep, ma_crosswalk, by.x = "county", by.y = "Name")
nrow(ma_rep2)


ma_trump_county <- aggregate(votes ~ County, 
                             data = ma_rep2[ma_rep2$candidate == "Donald Trump", ], FUN = sum)

names(ma_trump_county)[2] <- "trump_votes"

ma_total_county <- aggregate(votes ~ County, data = ma_rep2, FUN = sum)
names(ma_total_county)[2] <- "total_rep_votes"

ma_final <- merge(ma_trump_county, ma_total_county, by = "County")
ma_final$fraction_votes <- ma_final$trump_votes / ma_final$total_rep_votes
ma_final$trump_majority <- ifelse(ma_final$fraction_votes > 0.5, 1, 0)

ma_fips <- county_facts[!is.na(county_facts$state_abbreviation) & 
                          county_facts$state_abbreviation == "MA", c("fips", "area_name")]
ma_fips$area_name <- gsub(" County", "", ma_fips$area_name)

ma_final <- merge(ma_final, ma_fips, by.x = "County", by.y = "area_name")

ma_final_clean <- data.frame(state = "Massachusetts", state_abbreviation = "MA",
                             county = ma_final$County, fips = ma_final$fips, party = "Republican",
                             candidate = "Donald Trump", votes = ma_final$trump_votes, fraction_votes = ma_final$fraction_votes,
                             trump_majority = ma_final$trump_majority)

trump_votes <- trump_votes[trump_votes$state_abbreviation != "MA", ]
trump_votes <- rbind(trump_votes, ma_final_clean)
trump_votes <- trump_votes[order(trump_votes$state), ]

# ------------------- We continue with Rhode Island (RI).
# Now we move to Rhode Island (RI). We use the website: https://localwiki.org/ri/Cities_&_Towns
# to find in which counties do the different towns belong to.

ri_crosswalk <- data.frame(
  Town = c(
    # Bristol County
    "Barrington", "Bristol", "Warren",
    # Kent County
    "Coventry", "East Greenwich", "Warwick", "West Greenwich", "West Warwick",
    # Newport County
    "Jamestown", "Little Compton", "Middletown", "Newport", "Portsmouth", "Tiverton",
    # Providence County
    "Burrillville", "Central Falls", "Cranston", "Cumberland", "East Providence",
    "Foster", "Glocester", "Johnston", "Lincoln", "North Providence",
    "North Smithfield", "Pawtucket", "Providence", "Scituate", "Smithfield", "Woonsocket",
    # Washington County
    "Charlestown", "Exeter", "Hopkinton", "Narragansett", "New Shoreham",
    "North Kingstown", "Richmond", "South Kingstown", "Westerly"),
  County = c(rep("Bristol", 3), rep("Kent", 5), rep("Newport", 6), rep("Providence", 16),
             rep("Washington", 9)))

# We repeat the same procedure as we did with the previous states.
ri_rep <- votes[votes$state_abbreviation == "RI" & votes$party == "Republican", ]


ri_rep2 <- merge(ri_rep, ri_crosswalk, by.x = "county", by.y = "Town")

# Here we see what towns don't match.
setdiff(trump_votes[trump_votes$state_abbreviation == "RI", "county"]$county,
        ri_crosswalk$Town)

# We remove the two Mail Ballots and we continue re-doing the procedure.
ri_rep <- ri_rep[!ri_rep$county %in% c("Mail Ballots C.D. 1", "Mail Ballots C.D. 2"), ]

ri_rep2 <- merge(ri_rep, ri_crosswalk, by.x = "county", by.y = "Town")

ri_trump_county <- aggregate(votes ~ County, 
                             data = ri_rep2[ri_rep2$candidate == "Donald Trump", ], FUN = sum)
names(ri_trump_county)[2] <- "trump_votes"

ri_total_county <- aggregate(votes ~ County, data = ri_rep2, FUN = sum)
names(ri_total_county)[2] <- "total_rep_votes"

ri_final <- merge(ri_trump_county, ri_total_county, by = "County")
ri_final$fraction_votes <- ri_final$trump_votes / ri_final$total_rep_votes
ri_final$trump_majority <- ifelse(ri_final$fraction_votes > 0.5, 1, 0)

ri_fips <- county_facts[!is.na(county_facts$state_abbreviation) & 
                          county_facts$state_abbreviation == "RI", c("fips", "area_name")]
ri_fips$area_name <- gsub(" County", "", ri_fips$area_name)

ri_final <- merge(ri_final, ri_fips, by.x = "County", by.y = "area_name")

ri_final_clean <- data.frame(state = "Rhode Island", state_abbreviation = "RI",
                             county = ri_final$County, fips = ri_final$fips, party = "Republican",
                             candidate = "Donald Trump", votes = ri_final$trump_votes, fraction_votes = ri_final$fraction_votes,
                             trump_majority = ri_final$trump_majority)

trump_votes <- trump_votes[trump_votes$state_abbreviation != "RI", ]
trump_votes <- rbind(trump_votes, ri_final_clean)
trump_votes <- trump_votes[order(trump_votes$state), ]

# -------------- Now we continue with Vermont (VT).
# We find all the towns and their respective counties in the website: healthvermont.gov,
# in the following link https://www.healthvermont.gov/sites/default/files/documents/pdf/Towns%20by%20geographic%20area_COUNTY_DO_HSA.pdf
vt_crosswalk <- data.frame(
  Town = c(
    # Addison
    "Addison","Bridport","Bristol","Cornwall","Ferrisburg","Goshen","Granville",
    "Hancock","Leicester","Lincoln","Middlebury","Monkton","New Haven",
    "Orwell","Panton","Ripton","Salisbury","Shoreham","Starksboro",
    "Vergennes","Waltham","Weybridge","Whiting",
    # Bennington
    "Arlington","Bennington","Dorset","Glastenbury","Landgrove","Manchester",
    "Peru","Pownal","Readsboro","Rupert","Sandgate","Searsburg","Shaftsbury",
    "Stamford","Sunderland","Winhall","Woodford",
    # Caledonia
    "Barnet","Burke","Danville","Groton","Hardwick","Kirby","Lyndon","Newark",
    "Peacham","Ryegate","Sheffield","St. Johnsbury","Stannard","Sutton",
    "Walden","Waterford","Wheelock",
    # Chittenden
    "Bolton","Burlington","Charlotte","Colchester","Essex",
    "Hinesburg","Huntington","Jericho","Milton","Richmond","Shelburne",
    "South Burlington","St. George","Underhill","Westford","Williston","Winooski",
    # Essex
    "Averill","Bloomfield","Brighton","Brunswick","Canaan",
    "Concord","East Haven","Ferdinand","Granby","Guildhall","Lemington",
    "Lewis","Lunenburg","Maidstone","Norton","Victory",
    # Franklin
    "Bakersfield","Berkshire","Enosburgh","Fairfax","Fairfield","Fletcher",
    "Franklin","Georgia","Highgate","Montgomery","Richford","Sheldon",
    "St. Albans","St. Albans Town","Swanton",
    # Grand Isle
    "Alburgh","Grand Isle","Isle La Motte","North Hero","South Hero",
    # Lamoille
    "Belvidere","Cambridge","Eden","Elmore","Hyde Park","Johnson",
    "Morristown","Stowe","Waterville","Wolcott",
    # Orange
    "Bradford","Braintree","Brookfield","Chelsea","Corinth","Fairlee","Newbury",
    "Orange","Randolph","Strafford","Thetford","Topsham","Tunbridge",
    "Vershire","Washington","West Fairlee","Williamstown",
    # Orleans
    "Albany","Barton","Brownington","Charleston","Coventry","Craftsbury",
    "Derby","Glover","Greensboro","Holland","Irasburg","Jay","Lowell","Morgan",
    "Newport","Newport Town","Troy","Westfield","Westmore",
    # Rutland
    "Benson","Brandon","Castleton","Chittenden","Clarendon","Danby","Fair Haven",
    "Hubbardton","Ira","Killington","Mendon","Middletown Springs","Mount Holly",
    "Mount Tabor","Pawlet","Pittsfield","Pittsford","Poultney","Proctor",
    "Rutland","Rutland Town","Shrewsbury","Sudbury","Tinmouth","Wallingford",
    "Wells","West Haven","West Rutland",
    # Washington
    "Barre","Barre Town","Berlin","Cabot","Calais","Duxbury","East Montpelier",
    "Fayston","Marshfield","Middlesex","Montpelier","Moretown","Northfield",
    "Plainfield","Roxbury","Waitsfield","Warren","Waterbury","Woodbury","Worcester",
    # Windham
    "Athens","Brattleboro","Brookline","Dover","Dummerston","Grafton",
    "Guilford","Halifax","Jamaica","Londonderry","Marlboro","Newfane","Putney",
    "Rockingham","Somerset","Stratton","Townshend","Vernon","Wardsboro",
    "Westminster","Whitingham","Wilmington","Windham",
    # Windsor
    "Andover","Baltimore","Barnard","Bethel","Bridgewater","Cavendish",
    "Chester","Hartford","Hartland","Ludlow","Norwich","Plymouth","Pomfret",
    "Reading","Rochester","Royalton","Sharon","Springfield","Stockbridge",
    "Weathersfield","West Windsor","Weston","Windsor","Woodstock"),
  County = c(rep("Addison", 23), rep("Bennington", 17), rep("Caledonia", 17),
             rep("Chittenden", 17), rep("Essex", 16), rep("Franklin", 15),
             rep("Grand Isle", 5), rep("Lamoille", 10), rep("Orange", 17),
             rep("Orleans", 19), rep("Rutland", 28), rep("Washington", 20),
             rep("Windham", 23), rep("Windsor", 24)))

# VT Republican votes
vt_rep <- votes[votes$state_abbreviation == "VT" & votes$party == "Republican", ]

# Search for any umnatchings.
setdiff(trump_votes[trump_votes$state_abbreviation == "VT", "county"]$county,
        vt_crosswalk$Town)

# We repeat the same procedure as before.
vt_rep2 <- merge(vt_rep, vt_crosswalk, by.x = "county", by.y = "Town")

vt_trump_county <- aggregate(votes ~ County, 
                             data = vt_rep2[vt_rep2$candidate == "Donald Trump", ], FUN = sum)
names(vt_trump_county)[2] <- "trump_votes"

vt_total_county <- aggregate(votes ~ County, data = vt_rep2, FUN = sum)
names(vt_total_county)[2] <- "total_rep_votes"

vt_final <- merge(vt_trump_county, vt_total_county, by = "County")
vt_final$fraction_votes <- vt_final$trump_votes / vt_final$total_rep_votes
vt_final$trump_majority <- ifelse(vt_final$fraction_votes > 0.5, 1, 0)

vt_fips <- county_facts[!is.na(county_facts$state_abbreviation) & 
                          county_facts$state_abbreviation == "VT", c("fips", "area_name")]
vt_fips$area_name <- gsub(" County", "", vt_fips$area_name)

vt_final <- merge(vt_final, vt_fips, by.x = "County", by.y = "area_name")

vt_final_clean <- data.frame(state = "Vermont", state_abbreviation = "VT",
                             county = vt_final$County, fips = vt_final$fips, party = "Republican",
                             candidate = "Donald Trump", votes = vt_final$trump_votes, fraction_votes = vt_final$fraction_votes,
                             trump_majority = vt_final$trump_majority)

trump_votes <- trump_votes[trump_votes$state_abbreviation != "VT", ]
trump_votes <- rbind(trump_votes, vt_final_clean)
trump_votes <- trump_votes[order(trump_votes$state), ]

# ------------------ We continue to Wyoming (WY). As it seems here, in the 
# votes dataset, the counties are combined into pairs, so we will match both counties,
# with a single group.
wy_crosswalk <- data.frame(
  Group = c(
    "Albany-Natrona", "Albany-Natrona",
    "Campbell-Johnson", "Campbell-Johnson",
    "Converse-Niobrara", "Converse-Niobrara",
    "Crook-Weston", "Crook-Weston",
    "Fremont-Park", "Fremont-Park",
    "Goshen-Platte", "Goshen-Platte",
    "Hot Springs-Washakie", "Hot Springs-Washakie",
    "Laramie",
    "Sheridan-Big Horn", "Sheridan-Big Horn",
    "Sweetwater-Carbon", "Sweetwater-Carbon",
    "Teton-Sublette", "Teton-Sublette",
    "Uinta-Lincoln", "Uinta-Lincoln"),
  County = c(
    "Albany", "Natrona",
    "Campbell", "Johnson",
    "Converse", "Niobrara",
    "Crook", "Weston",
    "Fremont", "Park",
    "Goshen", "Platte",
    "Hot Springs", "Washakie",
    "Laramie",
    "Sheridan", "Big Horn",
    "Sweetwater", "Carbon",
    "Teton", "Sublette",
    "Uinta", "Lincoln"))

# Now we repeat the same procedure as we did with the previous ones.
wy_trump <- trump_votes[trump_votes$state_abbreviation == "WY", ]

wy_final <- merge(wy_trump, wy_crosswalk, by.x = "county", by.y = "Group")

wy_fips <- county_facts[!is.na(county_facts$state_abbreviation) & 
                          county_facts$state_abbreviation == "WY", c("fips", "area_name")]
wy_fips$area_name <- gsub(" County", "", wy_fips$area_name)

wy_final <- merge(wy_final, wy_fips, by.x = "County", by.y = "area_name")

wy_final_clean <- data.frame(state = "Wyoming", state_abbreviation = "WY",
                             county = wy_final$County, fips = wy_final$fips.y, party = "Republican",
                             candidate = "Donald Trump", votes = wy_final$votes, fraction_votes = wy_final$fraction_votes,
                             trump_majority = wy_final$trump_majority)

trump_votes <- trump_votes[trump_votes$state_abbreviation != "WY", ]
trump_votes <- rbind(trump_votes, wy_final_clean)
trump_votes <- trump_votes[order(trump_votes$state), ]

# ---------------------- Alaska (AK) and Kansas (KS).
# Alaska (AK) was excluded from the analysis due to an irreconcilable geographic mismatch between the two datasets. 
# The votes dataset reports results at the State House District level (40 districts), while the county_facts dataset 
# uses boroughs and census areas (29 units). Since these geographic boundaries do not align, 
# it is impossible to accurately match voting results to socioeconomic characteristics 
# without introducing significant measurement error. The same thing applies for Kansas (KS),
# which in the votes dataset it's split into Congressional Districts and therefore,
# we can't find an exact match eith the country facts dataset.

# We remove AK and KS from the datasets.
trump_votes_wo <- trump_votes[!trump_votes$state_abbreviation %in% c("AK", "KS"), ]

county_facts_wo <- county_facts[!is.na(county_facts$state_abbreviation) & 
                                  !county_facts$state_abbreviation %in% c("AK", "KS"), ]

# ----------- Join the datasets.
# First we check if there are any FIP codes that are in the country_facts_wo dataset and 
# not in trump_votes_wo dataset. 
only_in_facts <- setdiff(county_facts_wo$fips, trump_votes_wo$fips)

only_in_facts_df <- county_facts[county_facts$fips %in% only_in_facts, 
                                 c("fips", "area_name", "state_abbreviation")]

only_in_facts_df <- only_in_facts_df[order(only_in_facts_df$state_abbreviation), ]

# As it seems we do have several states or counties that were not included in the 
# trump_votes_wo dataset. In the case of CO, we didn't have any votes registered,
# for Republicans so we don't care. The same applies for ME. For ND (North Dakota) the
# dataset didn't have any votes in it. DC did not exist in the votes_dataset, and HI 
# had 60 population so it was not registered in the votes dataset. 
table(only_in_facts_df$state_abbreviation)

# We all keep the columns we want from the trump dtaaset.
trump_final <- trump_votes_wo[, c("fips", "fraction_votes", "trump_majority")]

# We inner join the two tables so that we don't have any bon-matching rows.
model_data <- merge(county_facts_wo, trump_final, by = "fips")

# ======================= Explanatory Data Analysis =======================
# Check if there are any NA values.
sum(is.na(model_data))

# Check the type of the data in the dataset.
str(model_data)

# We factorize the target variable and we change the 1's to Yes and 0's to No.
model_data$trump_majority <- factor(ifelse(model_data$trump_majority == 1, "Yes", "No"), levels = c("Yes", "No"))

table(model_data$trump_majority)
levels(model_data$trump_majority)
# We have 44 different states so if we were to include it in the model,
# we would have 43 dummy variables. Therefore we add a region variable in our
# model dataset that captures the geographic location of each state. 
unique(model_data$state_abbreviation)

model_data$region <- ifelse(model_data$state_abbreviation %in% 
                              c("CT","MA","NH","RI","VT","NJ","NY","PA"), "Northeast",
                            ifelse(model_data$state_abbreviation %in%
                                     c("IL","IN","MI","OH","WI","IA","MN","MO","NE","SD"), "Midwest",
                                   ifelse(model_data$state_abbreviation %in%
                                            c("AL","AR","FL","GA","KY","LA","MS","NC","SC","TN","VA","WV"), "Southeast",
                                          ifelse(model_data$state_abbreviation %in%
                                                   c("TX","OK","NM","AZ"), "Southwest",
                                                 "West"))))

# We factorize the variable.
model_data$region <- as.factor(model_data$region)
table(model_data$region)

# We remove variables that won't contribute to the modelling.
model_data <- model_data[, !names(model_data) %in% c("fips", "area_name", "state_abbreviation", "fraction_votes")]

# Numeric variables in the dataset.
index <-  sapply(model_data,class) == "numeric"
dataset_numeric <- model_data[,index]

install.packages("psych")
library(psych)
summary(dataset_numeric)
describe(dataset_numeric)

# We select to include the most interesting variables in the report, or 
# the ones that capture more the diversity in the United States.
selected <- c("AGE775214", "AGE295214", "RHI225214", "RHI325214", "RHI725214", 
              "EDU685213", "EDU635213", "INC910213", "PVY020213", "HSG495213", "HSG445213", 
              "POP060210","SEX255214", "LFE305213")

report_data <- model_data[, selected]
describe(report_data)

# Plot Density Plots for the Selected Variables.
plot_all_density <- function(report_data) {
  n_vars <- ncol(report_data)
  
  n_cols <- 4
  n_rows <- 4
  
  par(mfrow = c(n_rows, n_cols))
  
  for (i in 1:n_vars) {
    plot(density(report_data[, i], na.rm = TRUE), 
         main = names(report_data)[i],
         xlab = names(report_data)[i])
  }
}

plot_all_density(report_data)


# Plot Barplots for the target binary variable and for the categorical variable region.
par(mfrow = c(1, 2))

# Barplot for trump_majority
counts <- table(model_data$trump_majority)
percentages <- prop.table(counts) * 100
bp_trump_majority <- barplot(counts, main = "Distribution of Trump Majority",
                             ylab = "Count", xlab = "Trump Majority", ylim = c(0,2000))

text(x = bp_trump_majority, y = counts, labels = paste0(round(percentages, 1), "%"),
     pos = 3, cex = 0.9)

# Barplot for region
counts <- table(model_data$region)
percentages <- prop.table(counts) * 100
bp_region <- barplot(counts, main = "Distribution of Region",
                     ylab = "Count", xlab = "Region", ylim = c(0, 1200))

text(x = bp_region, y = counts, labels = paste0(round(percentages, 1), "%"),
     pos = 3, cex = 0.9)

# We see that there is a mild significant class imbalance.
table(model_data$trump_majority)
prop.table(table(model_data$trump_majority))

# Before we use any correlation test we check the normality
# of the numeric dataset, using the Lilliefors test. 
install.packages("nortest")
library(nortest)

lilliefors_test <- function(data){
  
  results <- data.frame(
    Variable = character(),
    Statistic = numeric(),
    P_value = numeric()
  )
  
  for(col in names(data)){
    
    test <- lillie.test(data[[col]])
    results <- rbind(results,
                     data.frame(
                       Variable = col,
                       Statistic = round(test$statistic, 4),
                       P_value = round(test$p.value, 4)))
  }
  
  return(results)
}

lilliefors_test(dataset_numeric)

# To check the correlation between our numerical variables, we'll use the Spearman method
cor_matrix <- cor(dataset_numeric, method = "spearman", use = "complete.obs")

# Get all pairs of correlations (excluding diagonal)
cor_pairs <- as.data.frame(as.table(cor_matrix))
cor_pairs <- cor_pairs[cor_pairs$Var1 != cor_pairs$Var2, ]

# Keep only unique pairs (avoid duplicates)
cor_pairs <- cor_pairs[as.character(cor_pairs$Var1) < as.character(cor_pairs$Var2), ]

# Sort by absolute correlation
cor_pairs <- cor_pairs[order(abs(cor_pairs$Freq), decreasing = TRUE), ]

# Show top 15
head(cor_pairs, 60)

library(corrplot)
corrplot(cor_matrix, method="number")

# We extract all pairs with correlation coefficient > 0.9
high_cor_pairs <- cor_pairs[abs(cor_pairs$Freq) > 0.9, ]

# We count how many times each variable comes up.
var_counts <- table(c(as.character(high_cor_pairs$Var1), as.character(high_cor_pairs$Var2)))

# Sort them in a decreasing order.
var_counts <- sort(var_counts, decreasing = TRUE)

print(var_counts)

# Plot Boxplots to observe how each numeric variable affect the target variable.
numeric_var_names <- names(dataset_numeric)

# Split into 4 groups to visualize better the plots.
groups <- list(numeric_var_names[1:13], numeric_var_names[14:26],
               numeric_var_names[27:39], numeric_var_names[40:51])

for (g in 1:4) {
  par(mfrow = c(4, 4))
  for (name in groups[[g]]) {
    boxplot(dataset_numeric[[name]] ~ model_data$trump_majority, xlab = "Trump Majority",
            ylab = name, main = name, col = c("lightgreen", "salmon"), outline = FALSE)  # remove the outliers to have a better view.
    
    # We also visualize the means, since we don't visualize outiers.
    means <- tapply(dataset_numeric[[name]], model_data$trump_majority, mean)
    points(1:2, means, pch = 16, col = "blue", cex = 2)
  }
}
par(mfrow=c(1,1))

# Create contingency table
region_trump <- table(model_data$region, model_data$trump_majority)

# Convert to proportions (row-wise)
region_trump_prop <- prop.table(region_trump, margin = 1) * 100

# Stacked barplot
barplot(t(region_trump_prop), col = c("lightgreen", "salmon"),
        legend.text = c("Yes", "No"), args.legend = list(x = "topright"),
        main = "Trump Majority by Region", xlab = "Region",
        ylab = "Percentage (%)")

# reference level change
model_data$trump_majority <- relevel(model_data$trump_majority, ref = "No")

contrasts(model_data$trump_majority)

# ====================== Train/Test Split ===============
# For the data partitioning we'll use the caret package.
library(caret)
# We set a random seed so that everytime we get the same split.
set.seed(42)

# We create a stratified 70/30 split based on the target variable. The
# createDataPartition preserves the class distribution of trump_majority
# in both the training and test sets.
train_idx  <- createDataPartition(model_data$trump_majority, p = 0.70, list = FALSE)
train_data <- model_data[train_idx, ]
test_data  <- model_data[-train_idx, ]

# ====================== Logistic Regression ==================
# Since we'll make use of Lasso, we'll need to scale the data at first,
# even though logistic regrression doesn't require data scaling.
numeric_cols <- names(train_data)[!names(train_data) %in% c("trump_majority", "region")]

# It is important to scale using the mean and standard deviation of the TRAINING set only,
# and then apply the same transformation to the test set.
# This simulates a real-world scenario where test data is unseen during training.
# Using preProcess from caret ensures this is done correctly and consistently.
preproc <- preProcess(train_data[, numeric_cols], method = c("center", "scale"))

train_scaled <- predict(preproc, train_data)
test_scaled  <- predict(preproc, test_data)

# Fit full logistic regression model (no penalty)
full_model <- glm(trump_majority ~ ., data = train_scaled, family = binomial)

summary(full_model)
# Check multicolinearity by removing all variables that have an Adj GVIF>3.16
library(car)
vif(full_model)

# Remove PST040210
model_minus_1 <- glm(trump_majority ~ .-PST040210, data = train_scaled, family = binomial)
vif(model_minus_1)

# Remove RHI125214
model_minus_2 <- glm(trump_majority ~ .-PST040210-RHI125214, data = train_scaled, family = binomial)
vif(model_minus_2)

# Remove PST045214
model_minus_3 <- glm(trump_majority ~ .-PST040210-RHI125214-PST045214, data = train_scaled, family = binomial)
vif(model_minus_3)

# Remove RHI825214 
model_minus_4 <- glm(trump_majority ~ .-PST040210-RHI125214-PST045214-RHI825214, data = train_scaled, family = binomial)
vif(model_minus_4)

# Remove HSD410213
model_minus_5 <- glm(trump_majority ~ .-PST040210-RHI125214-PST045214-RHI825214-HSD410213, data = train_scaled, family = binomial)
vif(model_minus_5)

# Remove SBO001207
model_minus_6 <- glm(trump_majority ~ .-PST040210-RHI125214-PST045214-RHI825214-HSD410213-SBO001207, data = train_scaled, family = binomial)
vif(model_minus_6)

# Remove BZA010213
model_minus_7 <- glm(trump_majority ~ .-PST040210-RHI125214-PST045214-RHI825214-HSD410213-SBO001207-BZA010213, data = train_scaled, family = binomial)
vif(model_minus_7)

# Remove POP010210
model_minus_8 <- glm(trump_majority ~ .-PST040210-RHI125214-PST045214-RHI825214-HSD410213-SBO001207-BZA010213-POP010210, data = train_scaled, family = binomial)
vif(model_minus_8)

# Remove HSG010214
model_minus_9 <- glm(trump_majority ~ .-PST040210-RHI125214-PST045214-RHI825214-HSD410213-SBO001207-BZA010213-POP010210-HSG010214, data = train_scaled, family = binomial)
vif(model_minus_9)

# Remove BZA110213
model_minus_10 <- glm(trump_majority ~ .-PST040210-RHI125214-PST045214-RHI825214-HSD410213-SBO001207-BZA010213-POP010210-HSG010214-BZA110213, data = train_scaled, family = binomial)
vif(model_minus_10)

# Remove RTN130207
model_minus_11 <- glm(trump_majority ~ .-PST040210-RHI125214-PST045214-RHI825214-HSD410213-SBO001207-BZA010213-POP010210-HSG010214-BZA110213-RTN130207, data = train_scaled, family = binomial)
vif(model_minus_11)

# Remove INC110213
model_minus_12 <- glm(trump_majority ~ .-PST040210-RHI125214-PST045214-RHI825214-HSD410213-SBO001207-BZA010213-POP010210-HSG010214-BZA110213-RTN130207-INC110213, data = train_scaled, family = binomial)
vif(model_minus_12)

# Remove POP815213
model_minus_13 <- glm(trump_majority ~ .-PST040210-RHI125214-PST045214-RHI825214-HSD410213-SBO001207-BZA010213-POP010210-HSG010214-BZA110213-RTN130207-INC110213-POP815213, data = train_scaled, family = binomial)
vif(model_minus_13)

# Remove NES010213
model_minus_14 <- glm(trump_majority ~ .-PST040210-RHI125214-PST045214-RHI825214-HSD410213-SBO001207-BZA010213-POP010210-HSG010214-BZA110213-RTN130207-INC110213-POP815213-NES010213, data = train_scaled, family = binomial)
vif(model_minus_14)

# Now after removing 14 variables no multicolinearity is present in our data (Adj GVIF<3.16)

summary(model_minus_14)

# ====================== LASSO Variable Selection =====================
library(glmnet)

X_train <- model.matrix(trump_majority ~ . -PST040210-RHI125214-PST045214-RHI825214-HSD410213
                        -SBO001207-BZA010213-POP010210-HSG010214-BZA110213 -RTN130207-INC110213-POP815213-NES010213, data = train_scaled)[, -1]

y_train <- ifelse(train_scaled$trump_majority == "Yes", 1, 0)
y_test  <- ifelse(test_scaled$trump_majority == "Yes", 1, 0)

table(y_train)

# nfolds = 10 means we use 10-fold cross validation to find the optimal lambda value
# type.measure = "class" means we select the best lambda based on the classification error
# The cross validation process, splits the training data into 10 equal folds
# and for each lambda value, trains on 9 folds and validates on the remaining fold.
# After that repeats 10 times so every fold is used as validation once
# and selects the lambda that minimizes the average classification error.

set.seed(42)
cv_lasso <- cv.glmnet(X_train, y_train, family = "binomial", alpha = 1, nfolds = 10, type.measure = "class")

plot(cv_lasso)

lasso_coefs <- coef(cv_lasso, s = "lambda.1se")
lasso_coefs

logit_model <- glm(trump_majority ~ PST120214 + AGE135214 + AGE295214 + AGE775214 +
                     SEX255214 + RHI225214 + RHI325214 + RHI425214 + RHI625214 + RHI725214 + POP715213 + 
                     EDU635213 + EDU685213 + VET605213 + HSG445213 + HSG096213 + INC910213 + PVY020213 + BZA115213 +
                     SBO215207 + SBO515207 + SBO415207 + MAN450207 + LND110210 + POP060210 + region, data = train_scaled, family = "binomial")

summary(logit_model)

# Predictions in the test set
logit_pred_prob <- predict(logit_model, newdata = test_scaled, type = "response")
logit_pred_class <- ifelse(logit_pred_prob > 0.5, 1, 0)

confusionMatrix(as.factor(logit_pred_class), as.factor(y_test), positive = "1")

# Re do it again but this time set the selected type measure to be auc.
set.seed(42)
cv_lasso_auc <- cv.glmnet(X_train, y_train, family = "binomial", alpha = 1, nfolds = 10, type.measure = "auc")

plot(cv_lasso_auc)

lasso_coefs_auc <- coef(cv_lasso_auc, s = "lambda.1se")
lasso_coefs_auc

logit_model_auc <- glm(trump_majority ~ PST120214 + AGE295214 + AGE775214 + SEX255214 + 
                         RHI225214 + RHI325214 + RHI725214 + POP715213 + EDU635213 + EDU685213 + VET605213 +
                         HSG445213 + HSG096213 + PVY020213 + SBO515207 + SBO415207 + LND110210 + region, data = train_scaled, family = "binomial")

summary(logit_model_auc)

logit_pred_prob_auc <- predict(logit_model_auc, newdata = test_scaled, type = "response")
logit_pred_class_auc <- ifelse(logit_pred_prob_auc > 0.5, 1, 0)

confusionMatrix(as.factor(logit_pred_class_auc), as.factor(y_test), positive = "1")

# As we can see both models are very similar when it comes to prediction.
# So in that case it would be wiser to select the model with fewer variables, to 
# avoid the problem of overfitting, and to be more explainable.

# In order to explain the model, we re-fit the model but now on unscaled data.
logit_model_unscaled <- glm(trump_majority ~ PST120214 + AGE295214 + AGE775214 +
                              SEX255214 + RHI225214 + RHI325214 + RHI725214 + POP715213 + 
                              EDU635213 + EDU685213 + VET605213 + HSG445213 + HSG096213 + PVY020213 +
                              SBO515207 + SBO415207 + LND110210 + region, data = train_data, family = "binomial")

summary(logit_model_unscaled)

# RESULTS INTERPRETATION
confint(logit_model_unscaled)
exp(cbind(coef(logit_model_unscaled), confint(logit_model_unscaled)))

# ====================== Model Evaluation with 5-fold CV ======================
# We change the levels so that we can be compatible with the caret package.
train_scaled$trump_majority <- factor(train_scaled$trump_majority, levels = c("Yes", "No"))
test_scaled$trump_majority  <- factor(test_scaled$trump_majority, levels = c("Yes", "No"))
train_data$trump_majority   <- factor(train_data$trump_majority, levels = c("Yes", "No"))
test_data$trump_majority    <- factor(test_data$trump_majority, levels = c("Yes", "No"))

# We set up cross-validation control. We split the trainig data to 5 equal folds,
# and we set classProbs = TRUE so that we compute the class probabilities needed for ROC/AUC.
# With two class summary we use AUC, Sensitivity and Specificity as metrics.
train_control <- trainControl(method = "cv", number = 5,
                              classProbs = TRUE, savePredictions = TRUE, summaryFunction = twoClassSummary)

logit_cv <- train(trump_majority ~ PST120214 + AGE295214 + AGE775214 + 
                    SEX255214 + RHI225214 + RHI325214 + RHI725214 + POP715213 + EDU635213 + EDU685213 + VET605213 + 
                    HSG445213 + HSG096213 + PVY020213 + SBO515207 + SBO415207 + LND110210 + region, 
                  data = train_scaled, method = "glm", family = "binomial", trControl = train_control, metric = "ROC")

print(logit_cv)

logit_test_fitted <- predict(logit_cv, test_scaled, type = "prob")
logit_test_fitted_prob <- factor(ifelse(logit_test_fitted[,"Yes"] > 0.5, "Yes", "No"), levels = c("Yes", "No"))

# ROC Curve Plot.
install.packages("MLeval")
library(MLeval)
logit_evalm <- evalm(logit_cv)

# Metrics for the test_data
logit_matrix <- confusionMatrix(as.factor(logit_test_fitted_prob), test_scaled$trump_majority, positive = "Yes")

# ROC/AUC in the test_set.
library(pROC)
roc_logit <- roc(as.numeric(test_scaled$trump_majority == "Yes"), logit_test_fitted[, "Yes"])

# ================================= NAIVE BAYES =================================

install.packages("e1071")
library(e1071)

# Naive Bayes does not require scaling or multicollinearity treatment
# as it assumes independence between variables by definition. Therefore, we use
# all available variables and unscaled data.
nb_cv <- train(trump_majority ~ ., data = train_data, method = "naive_bayes", trControl = train_control, metric = "ROC")

print(nb_cv)

nb_test_fitted <- predict(nb_cv, test_data, type = "prob")
nb_test_fitted_prob <- factor(ifelse(nb_test_fitted[,"Yes"] > 0.5, "Yes", "No"), levels = c("Yes", "No"))

# Metrics for the Test_set
nb_matrix <- confusionMatrix(as.factor(nb_test_fitted_prob), test_data$trump_majority, positive = "Yes")
# ROC/AUC in the test_set.
roc_nb_test <- roc(as.numeric(test_data$trump_majority == "Yes"), nb_test_fitted[, "Yes"])

# ============================= TREE ===================================
install.packages("rpart.plot")
library(rpart)
library(rpart.plot)

# Decision Tree automatically performs variable selection through its splitting
# criteria, so we use all available variables and unscaled data.
# First we do cross-validation on the complexity parameter to see which one,
# has the best trade-off of simplicity and scoring.
tree_cv <- train(trump_majority ~ ., data = train_data, method = "rpart",
                 trControl = train_control, metric = "ROC", tuneGrid = data.frame(cp = seq(0.001, 0.05, by = 0.002)))

print(tree_cv)
plot(tree_cv)

# We tried a lot of combinations and we decided to go with cp = 0.017. Gini impurity,
# is the default option here.
tree_cv <- train(trump_majority ~ ., data = train_data, method = "rpart",
                 trControl = train_control, metric = "ROC", tuneGrid = data.frame(cp = 0.017))

print(tree_cv)
# We make use of rpart.plot to visualize the tree. The "extra = 104", gives us,
# 3 values in each node (top-bottom): the majority class in each node, the class probabilities,
# p(yes)/p(no), and the percentage of the observations that reach the node.
rpart.plot(tree_cv$finalModel, main = "Decision Tree", type = 4, extra = 104)

tree_test_fitted <- predict(tree_cv, test_data, type = "prob")
tree_test_fitted_prob <- factor(ifelse(tree_test_fitted[,"Yes"] > 0.5, "Yes", "No"), levels = c("Yes", "No"))

# Confusion Matrix
tree_matrix <- confusionMatrix(tree_test_fitted_prob, test_data$trump_majority, positive = "Yes")

# ROC
roc_tree <- roc(as.numeric(test_data$trump_majority == "Yes"), tree_test_fitted[, "Yes"])

# Variable importance
roc_imp_tree <- varImp(tree_cv, scale = FALSE)
plot(roc_imp_tree, main = "Variable Importance")


# ===================== CLUSTERING ==========================

# Here we define first the demographic variables.
demographic <- c("PST045214", "PST040210", "PST120214", "POP010210", "AGE135214", 
                 "AGE295214", "AGE775214", "SEX255214", "RHI125214", "RHI225214", "RHI325214", 
                 "RHI425214", "RHI525214", "RHI625214", "RHI725214", "RHI825214", "POP715213", 
                 "POP645213", "POP815213", "EDU635213", "EDU685213", "VET605213")

# And the rest we name them as economy variables.
economy <- names(county_facts)[!names(county_facts) %in% c(demographic, "fips", "area_name", "state_abbreviation")]

# Create a demographic dataset and remove any NA's.
demo_data <- county_facts[c("fips", "area_name", "state_abbreviation", demographic)]
demo_data <- na.omit(demo_data)

# Create economy dataset
econ_data <- county_facts[c("fips", economy)]
econ_data <- na.omit(econ_data)

# We check the correlation between the demographic variables using the Spearman method
# in order to identify and remove highly correlated variables before clustering.
cor_matrix_demo <- cor(demo_data[, demographic], method = "spearman")
cor_pairs_demo <- as.data.frame(as.table(cor_matrix_demo))
cor_pairs_demo <- cor_pairs_demo[cor_pairs_demo$Var1 != cor_pairs_demo$Var2, ]
cor_pairs_demo <- cor_pairs_demo[as.character(cor_pairs_demo$Var1) < as.character(cor_pairs_demo$Var2), ]
cor_pairs_demo <- cor_pairs_demo[order(abs(cor_pairs_demo$Freq), decreasing = TRUE), ]
high_cor_demo <- cor_pairs_demo[abs(cor_pairs_demo$Freq) > 0.9, ]
var_counts_demo <- table(c(as.character(high_cor_demo$Var1), 
                           as.character(high_cor_demo$Var2)))
var_counts_demo <- sort(var_counts_demo, decreasing = TRUE)
print(var_counts_demo)

# We remove PST045214, PST040210, POP010210 and VET605213 as they are highly correlated
# with the remaining variables (population counts).
library(cluster)
keep_vars <- c("PST120214", "AGE135214", "AGE295214", "AGE775214",
               "SEX255214", "RHI125214", "RHI225214", "RHI325214", "RHI425214", "RHI525214", 
               "RHI625214", "RHI725214", "RHI825214", "POP715213", "POP645213", "POP815213", "EDU635213", "EDU685213")

# Scale the demographic variables for clustering (Because of the K-means).
demo_scaled_clust <- scale(demo_data[, keep_vars])

# We use the Silhouette and Elbow methods to determine the optimal number of clusters.
sil_scores <- sapply(2:10, function(k) {
  set.seed(42)
  km <- kmeans(demo_scaled_clust, centers = k, nstart = 25, iter.max = 100)
  mean(silhouette(km$cluster, dist(demo_scaled_clust))[, 3])
})

par(mfrow=c(1,2))
plot(2:10, sil_scores, type = "b", xlab = "Number of clusters", ylab = "Average Silhouette Width",
     main = "Silhouette Plot")

within_s_squares <- sapply(2:10, function(k) {
  set.seed(42)
  kmeans(demo_scaled_clust, centers = k, nstart = 25, iter.max = 100)$tot.withinss
})
plot(2:10, within_s_squares, type = "b", xlab = "Number of clusters", ylab = "Total Within Sum of Squares", main = "Elbow Plot")
par(mfrow=c(1,1))

# After reviewing all the possible options we decide to go with k=4 clusters.
set.seed(42)
km4 <- kmeans(demo_scaled_clust, centers = 4, nstart = 25, iter.max = 100)
demo_data$cluster <- km4$cluster

# Silhouette plot for k=4
sil_km4 <- silhouette(km4$cluster, dist(demo_scaled_clust))
plot(sil_km4, border = NA, main = "Silhouette Plot, K-means k=4")

# Cluster profiles with demographic variables
cluster_profiles <- aggregate(demo_data[, keep_vars], by = list(cluster = demo_data$cluster), FUN = mean)
print(round(cluster_profiles, 2))

# Range fo the candidate variables to be removed.
library(psych)
describe(demo_data[, keep_vars])

#____________Variable Removal: 3 variables _____________________

keep_vars <- c("PST120214", "AGE135214", "AGE295214", "AGE775214", "RHI125214", 
               "RHI225214", "RHI325214", "RHI425214", "RHI625214", "RHI725214",
               "RHI825214", "POP645213", "POP815213", "EDU635213", "EDU685213")

demo_scaled_clust <- scale(demo_data[, keep_vars])

sil_scores <- sapply(2:10, function(k) {
  set.seed(42)
  km <- kmeans(demo_scaled_clust, centers = k, nstart = 25, iter.max = 100)
  mean(silhouette(km$cluster, dist(demo_scaled_clust))[, 3])
})

# Elbow method
wss <- sapply(2:10, function(k) {
  set.seed(42)
  kmeans(demo_scaled_clust, centers = k, nstart = 25, iter.max = 100)$tot.withinss
})

par(mfrow = c(1, 2))
plot(2:10, sil_scores, type = "b", xlab = "Number of clusters", ylab = "Average Silhouette Width", main = "Silhouette Method")

plot(2:10, wss, type = "b", xlab = "Number of clusters", ylab = "Total Within Sum of Squares", main = "Elbow Method")
par(mfrow = c(1, 1))

# We select k=5 clusters. 
set.seed(42)
km5 <- kmeans(demo_scaled_clust, centers = 5, nstart = 25, iter.max = 100)

sil_km5 <- silhouette(km5$cluster, dist(demo_scaled_clust))
plot(sil_km5, border = NA, main = "Silhouette Plot, K-means k=5")

demo_data$cluster <- km5$cluster

# Cluster profiles with the mean of the demographic variables.
cluster_profiles <- aggregate(demo_data[, keep_vars], by = list(cluster = demo_data$cluster), FUN = mean)
print(round(cluster_profiles, 2))

# Add cluster labels to econ_data.
econ_data$cluster <- demo_data$cluster[match(econ_data$fips, demo_data$fips)]

# Economy profiles with means again.
econ_profiles <- aggregate(econ_data[, economy], by = list(cluster = econ_data$cluster), FUN = mean)
print(round(econ_profiles, 2))

# States per cluster plot.
par(mfrow = c(2, 3))

for (k in 1:5) {
  # Filter the states of cluster k
  cluster_states <- demo_data$state_abbreviation[demo_data$cluster == k]
  
  # Count the states in each cluster in a decreasing order 
  state_counts <- sort(table(cluster_states), decreasing = TRUE)
  
  # Keep only the top 10 states
  top10 <- head(state_counts, 10)
  
  barplot(top10, main = paste("Cluster", k, "Top 10 States"),ylab = "Number of Counties")
}
par(mfrow = c(1, 1))

#____________________________________

# ++++++++++++ Model Based Clustering (Not used) ++++++++++++++
install.packages("mclust")
library(mclust)

mc <- Mclust(demo_data[, keep_vars], G = 2:8)
summary(mc)

# BIC plot
plot(mc, what = "BIC")
mc$G
mc$modelName

# Silhouette
sil_mc <- silhouette(mc$classification, dist(scale(demo_data[, keep_vars])))
mean(sil_mc[,3])
plot(sil_mc, border = NA, main = "Silhouette Plot - Mclust")

# ++++++++++++ Hierarchical Clustering with Ward Linkage (Not used) ++++++++

# Mahalanobis distance.
x0 <- demo_data[, keep_vars]
dM <- as.dist(apply(x0, 1, function(i) mahalanobis(x0, i, cov = cov(x0))))

hc <- hclust(dM, method = "ward")
plot(hc, labels = FALSE)

# Silhouette values k=2-8.
residual <- NULL
for (k in 2:8) {
  clas <- cutree(hc, k = k)
  sil <- silhouette(clas, dM)
  residual <- c(residual, mean(sil[, 3]))
}

plot(2:8, residual, type = "b", xlab = "clusters", main = "Average Silhouette, Hierarchical Ward with Mahalanobis")

# Heavily affected by outliers.
# Cluster 1 has 3137 counties and the rest have less than 5.
clas_hc <- cutree(hc, k = 4)
table(clas_hc)
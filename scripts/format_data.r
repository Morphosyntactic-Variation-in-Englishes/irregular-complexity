### R code to generate the dataset containing the complexity metric of
### individual texts and language-external information, as presented in Ehret, Katharina. Accepted.
### The relationship between socioeconomic variables and irregularity-based
### complexity: A corpus study of English varieties. Linguistics: An Interdisciplinary Journal of the Language Sciences.



## load packages

library(data.table)
library(tidyverse)

## prepare frequency counts for further analysis

# read csv

mydata <- fread("data/irregular_counts_19Dec2025.csv")

# extract and add area code

mydata[, ":=" (area = gsub( "([A-Z]*)(_)*(S1A-[0-9]*|s1a-[0-9]*|[0-9]*)([0-9]*_clean)*(_R1000.txt)", "\\1", mydata$filename))]


# add language ID based on area code; IDs are taken from eWAVE/DemographicDatabase

mydata <- mydata |> 
mutate (ID = as.factor(area), .before = 1) |>
mutate (#FRED
	ID = ifelse(area == "INV", "2", ID), #ScH
	ID = ifelse(area == "ROC", "2", ID),
	ID = ifelse(area == "SUT", "2", ID),
	ID = ifelse(area == "ELN", "2", ID), #ScL
	ID = ifelse(area == "MLN", "2", ID),
	ID = ifelse(area == "ANS", "2", ID), 
	ID = ifelse(area == "BAN", "2", ID),
	ID = ifelse(area == "DFS", "2", ID),
	ID = ifelse(area == "FIF", "2", ID),
	ID = ifelse(area == "KCD", "2", ID),
	ID = ifelse(area == "KRS", "2", ID),
	ID = ifelse(area == "LKS", "2", ID),
	ID = ifelse(area == "PEE", "2", ID),
	ID = ifelse(area == "PER", "2", ID),
	ID = ifelse(area == "SEL", "2", ID),
	ID = ifelse(area == "WLN", "2", ID),
	ID = ifelse(area == "KEN", "9", ID), #Southeast
	ID = ifelse(area == "SFK", "9", ID),
	ID = ifelse(area == "LND", "9", ID),
	ID = ifelse(area == "MDX", "9", ID),
	ID = ifelse(area == "LEI", "80", ID), #Midlands
	ID = ifelse(area == "SAL", "80", ID),
	ID = ifelse(area == "WAR", "80", ID),
	ID = ifelse(area == "NTT", "80", ID),
	ID = ifelse(area == "DUR", "6", ID), #North
	ID = ifelse(area == "NBL", "6", ID),
	ID = ifelse(area == "LAN", "6", ID),
	ID = ifelse(area == "WES", "6", ID),
	ID = ifelse(area == "YKS", "6", ID),
	ID = ifelse(area == "DEN", "5", ID), #Wales
	ID = ifelse(area == "GLA", "5", ID),
	ID = ifelse(area == "IOM", "4", ID), #Man
	ID = ifelse(area == "CON", "7", ID), #Southwest
	ID = ifelse(area == "DEV", "7", ID),
	ID = ifelse(area == "OXF", "7", ID),
	ID = ifelse(area == "SOM", "7", ID), 
	ID = ifelse(area == "WIL", "7", ID),
	ID = ifelse(area == "HEB", "82", ID), #Heb
	#ICE
	ID = ifelse(area == "AU", "59", ID),
	ID = ifelse(area == "CAN", "79", ID),
	ID = ifelse(area == "GB", "78", ID), 
	ID = ifelse(area == "GH", "39", ID), #101 files as 029 had a backup file which was labelled 292; the two files are not identical in content
	ID = ifelse(area == "HK", "56", ID),
	ID = ifelse(area == "IND", "52", ID),
	ID = ifelse(area == "IRE", "3", ID),
	ID = ifelse(area == "JA", "26", ID), 
	ID = ifelse(area == "NG", "41", ID),
	ID = ifelse(area == "NZ", "64", ID),
	ID = ifelse(area == "PHI", "75", ID),
	ID = ifelse(area == "SIN", "57", ID),
	ID = ifelse(area == "SL", "55", ID),
	ID = ifelse(area == "TT", "81", ID),
	ID = ifelse(area == "UG", "47", ID),
	ID = ifelse(area == "EA", "46", ID), #only Kenya 
	#SBCSAE	
	ID = ifelse(area == "SBC", "14", ID)
	)

# convert ID to integer

mydata <- mydata |>  mutate_at("ID", as.integer) 


## create dataset including language-external data

# load language-external data; taken from https://zenodo.org/records/17549800 (version 1.1, last accessed 7 November 2025)

langs <- fread("data/languages_DOVE.csv") 

# add corpus information for languages

langs$corpus <- c("FRED", "ICE", "FRED", "FRED", "FRED", "FRED", "FRED", "SBCSAE", "ICE", "ICE", "ICE", "ICE", "ICE", "ICE", "ICE", "ICE", "ICE", "ICE", "ICE", "ICE", "ICE", "ICE", "FRED", "ICE", "FRED")


# join demographic data with complexity data

mydata <- full_join(mydata, langs, by= "ID", multiple="all", relationship="many-to-many")

# rename columns to avoid confusion

mydata <- rename(mydata, language_ID = ID)

mydata <- rename(mydata, language_name = name)

# drop area; no longer used

mydata <- mydata[, area := NULL]

# save final dataset for further analyses

#fwrite(mydata, "data/irregular_complexity_data.csv") # uncomment at first usage




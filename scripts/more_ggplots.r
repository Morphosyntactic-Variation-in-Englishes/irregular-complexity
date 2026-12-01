### R code for visualising the distribution of variables as
### described in Ehret, Katharina. Accepted. The relationship between
### socioeconomic variables and irregularity-based complexity: Corpus study of
### English varieties. Linguistics: An Interdisciplinary Journal of the Language Sciences.

## setting up

# libraries

library(tidyverse)
library(ggplot2)
library(ggrepel)
library(viridisLite) #for colour-blind friendly palette
library(scales)
library(data.table)
library(rstatix)
library(ggpubr)


# either load formatted data and transform variables; adjust paths if applicable

df <- fread("data/irregular_complexity_data.csv")

source("scripts/transform.variables.r")

# or generate the data from scratch; recommended at first usage

#source("scripts/format_data.r")

#source("scripts/transform.variables.r")


## Note: Before saving the graphs, the plot window needs to be enlarged manually 


################################################################

### visualise irregular bound morphemes by varieties

## aggregate variety-level visualisation

# aggregate 

mycols <- c("irregular_tags","total_no_tokens")

byVar <- df %>%  
   group_by(language_name) %>%  # group data by variety
   		summarise(across(all_of(mycols), list(sum = sum)))


# calculate relative frequency of irregular tags (ptw)

byVar <- byVar %>% mutate(irregular_tags_ptw =
		    ((irregular_tags_sum/total_no_tokens_sum)*1000))  


# add language type

byVar$language_type <- c("L1c", "L1c", "L1c", "L1c", "L1c", "L1t", "L1t", "L1t", "L1t", "L2", "L1t", "L2", "L2", "L1c", "L2", "L2", "L1c", "L1c", "L2", "L1c", "L1t", "L2", "L2", "L2", "L1c")


# add nice labels

byVar$niceNames <- c("Australian English", "British English", "Canadian English", "Coll American English", "Coll Singapore English", "English dialects Midlands", "English dialects North", "English dialects Southeast", "English dialects Southwest", "Ghanaian English", "Hebridean English", "Hong Kong English", "Indian English", "Irish English", "Jamaican English", "Kenyan English", "Manx English", "New Zealand English", "Nigerian English", "Philippine English", "Scottish English", "Sri Lankan English", "Trinidadian English", "Ugandan English", "Welsh English")

# plot relative frequencies

# by variety type

# create a factor which allows sorting the varieties by type

vars_sorted <- byVar %>% # create vector of varieties sorted by type
  distinct(language_type, niceNames) %>% # make sure each variety is only represented once
  arrange(language_type, niceNames) %>% # sort alphabetically first by type, then variety
  pull(niceNames) # pull the variety into a factor

# plot

barByVar <-  byVar %>% 
  mutate(niceNames = factor(niceNames, vars_sorted)) %>% #  make sure variety is sorted according to vars_sorted vector

  ggplot(aes(x=niceNames, y= irregular_tags_ptw, fill=language_type)) +
 	
	geom_bar(stat="identity", width=0.5) +
	coord_flip() +
	scale_color_manual(values = c("#3B2F5EFF", "#366A9FFF", "#54C9ADFF"), aesthetics="fill", name="Type") +
	theme_minimal(base_size=13)   +
	labs(title = NULL, x = "Variety", y = "Irregular bound morphemes (ptw)") +
  	theme(axis.text.y = element_text(size= 11)) 


#ggsave("pics/bars_irregularityPTW_byVariety.jpeg", dpi=600, unit="mm", width=180)


### file-level visualisations

## boxplots with counts ptw

df <- df  %>% mutate(irregular_tags_ptw =
		    ((irregular_tags/total_no_tokens)*1000))  


# create a factor which allows sorting the varieties by type

df_sorted <- df %>% # create vector of varieties sorted by type
  distinct(language_type, language_name) %>% # make sure each variety is only represented once
  arrange(language_type, language_name) %>% # sort alphabetically first by type, then variety
  pull(language_name) # pull the variety into a factor

# plot

p <-  df %>% 
  mutate(language_name = factor(language_name, df_sorted)) %>% #  make sure variety is sorted according to sorted df

	ggplot() +
	aes(x = language_name, y = irregular_tags_ptw, colour= language_type) +
  	
	coord_flip() +
	scale_color_manual(values = c("#3B2F5EFF", "#366A9FFF", "#54C9ADFF"), name="Type") +
	theme_minimal(base_size=13) +
	
	scale_x_discrete(labels=c("Australian English","British English","Canadian English", "Coll American English", "Coll Singapore English", "Irish English", "Manx English", "New Zealand English", "Philippine English",  "Welsh English", "English dialects Midlands", "English dialects North", "English dialects Southeast", "English dialects Southwest", "Hebridean English" , "Scottish English", "Ghanaian English", "Hong Kong English", "Indian English", "Jamaican English", 
 "Kenyan English", "Nigerian English", "Sri Lankan English", "Trinidadian English","Ugandan English")) +

	labs(title = NULL, x = NULL, y = "Irregular bound morphemes (ptw)") + #use for combined graph

	theme(axis.text.y = element_text(size= 11)) 


boxByVar <- p + geom_boxplot() + 
	stat_summary(fun=mean, colour="black", size=0.5, shape=23, fill="black")


#ggsave("pics/boxplots_irregularityPTW_byVariety.jpeg", dpi=600, unit="mm", width=180)


# create combined plot

ggarrange(barByVar, boxByVar, ncol=2, common.legend=F) 

ggsave("pics/distributions_byVariety.jpeg", dpi=600)


### scatter plots with socioeconomic variables by varieties and contact type

# nice labels and formatting

niceVars <- c(Migration = "z_migration", Education = "z_education", GNI = "z_GNI", GNI_orig = "GNI", Literacy = "z_literacy") #need to avoid clash of duplicate names

df.nice <- rename(df, all_of(niceVars)) 

df.nice.long <- df.nice |> pivot_longer(
			      cols = c("Migration", "Education", "GNI", "Literacy"),
			      names_to = "socioeconomic",
			      values_to = "values"
			      )

# create a factor which allows sorting the varieties by type

dfl.sorted <- df.nice.long %>% # create vector of varieties sorted by type
  distinct(language_type, language_name) %>% # make sure each variety is only represented once
  arrange(language_type, language_name) %>% # sort alphabetically first by type, then variety
  pull(language_name) # pull the variety into a factor

# plot

df.nice.long %>% 
  
mutate(language_name = factor(language_name, dfl.sorted)) %>% #  make sure variety is sorted according to vars_sorted vector

ggplot(aes(x =language_name , y = values, colour=language_type)) + 
		
		geom_point(size=3) +
		facet_wrap(~ socioeconomic)  + 
		coord_flip() +
		scale_color_manual(values = c("#3B2F5EFF", "#366A9FFF", "#54C9ADFF"), name="Type") +

	scale_x_discrete(labels=c("Australian English","British English","Canadian English", "Coll American English", "Coll Singapore English", "Irish English", "Manx English", "New Zealand English", "Philippine English",  "Welsh English", "English dialects Midlands", "English dialects North", "English dialects Southeast", "English dialects Southwest", "Hebridean English" , "Scottish English", "Ghanaian English", "Hong Kong English", "Indian English", "Jamaican English", 
 "Kenyan English", "Nigerian English", "Sri Lankan English", "Trinidadian English","Ugandan English")) +
	
		theme_minimal(base_size=13) +
		labs(title = NULL, x = "Variety", y = "Standardised scores") +
		#theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))
   		theme(axis.text.y = element_text(size= 12)) 


ggsave("pics/socioeconomicVars_byVariety.jpeg", dpi=600, unit="mm", width=180)



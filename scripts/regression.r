### R code to build data, apply modelling transformations and run regression
### analyses as described in Ehret, Katharina. Accepted. The relationship between
### socioeconomic variables and irregularity-based complexity: A corpus study of
### English varieties. Linguistics: An Interdisciplinary Journal of the Language Sciences.

### setting the stage

# libraries

library(tidyverse)
library(lme4)
library(performance)
library(JGmermod) #for kappa
library(ggeffects)
library(broom.mixed)
#library(viridisLite) #for colour-blind friendly palette; plasma
library(scales)
library(ggpubr) # arrange plots
library(modelbased) # for random effects estimats/CIs

# turn scientific notation off

#options(scipen=999)


# run to build final formatted dataset for subsequent analyses; make sure to download the demographic data from github first

#source("scripts/format_data.r")

# load final formatted dataset and apply modelling transformations

source("scripts/transform.variables.r")


#####################################################################

### build regression model for irregular bound markers; offset for tokens per thousand words (log transformed)

# formula for Poisson regression; standard for count data

mod.poi <- glmer(irregular_tags ~ z_migration + z_literacy + z_GNI + z_education +
	  	
	  	#varying intercepts 
	   	(1 | macro_region) + 
	  	(1|corpus) +

		offset(log_tokens_ptw), data = df, family="poisson"
		)

# check assumptions

overdisp_fun(mod.poi) #overdispersion at p < 0

check_zeroinflation(mod.poi)

check_collinearity(mod.poi)

kappa.mer(mod.poi)


## address overdispersion by using negative binomial regression

mod.nb <- glmer.nb(irregular_tags ~ z_migration  + z_literacy + z_GNI + z_education +
	  	
		      	#varying intercepts 
			(1 | macro_region) + 
			(1|corpus) +
			     
			offset(log_tokens_ptw), data = df
			)

# check assumptions

overdisp_fun(mod.nb) # ratio 0.99, p-value = 0.6

check_zeroinflation(mod.nb) # no zeros

check_collinearity(mod.nb) # low collinearity

kappa.mer(mod.nb)

# look at model

summary(mod.nb)

## get significance of fixed effects via LRT

drop1(mod.nb, test="Chisq")

##  calculate and plot profiled confidence intervals for fixed effects (based on code from Winter (2020: 183))

fixedTerms <-  c("z_migration", "z_literacy", "z_GNI", "z_education") #fixed

mod.nb_CI <- tidy(mod.nb, conf.int = TRUE, type =c("profile")) |>
		filter(term %in% fixedTerms)

# add nice labels

mod.nb_CI$niceLabels <- c("Migration rate", "Literacy rate", "GNI", "Education")

#write.csv(mod.nb_CI, "stats/mod.nb_confintsFixed.csv", row.names=F)


# order coefficients by estimate and relevel

mod.nb_CIordered <- arrange(mod.nb_CI, estimate)$niceLabels

mod.nb_CI <- mutate(mod.nb_CI , niceLabels = factor(niceLabels, levels = mod.nb_CIordered))


# plot 

mod.nb_CI |> ggplot(aes(x=niceLabels, y=estimate)) +
		geom_pointrange(aes(ymin =conf.low, ymax = conf.high), color= "#3B2F5EFF", show.legend=F) +
		geom_hline(yintercept = 0, linetype = 2) +
	 	coord_flip() + labs(title = NULL, x = "Fixed effects", y="Coefficient estimates") +
 	 	theme_minimal(base_family="Arial", base_size=12) +
	 	theme(axis.text.x = element_text(size = 11), axis.text.y = element_text(size = 11))


ggsave("pics/mod.nb_dotswithCI.jpeg", dpi=600, unit="mm", width=180)


## get significance of random effects via LRT

# remove varying intercept for region -> singular; nearly unidentifiable

mod.nb_region0 <- glmer.nb(irregular_tags ~ z_migration + 
			      z_literacy + z_GNI + z_education +
			      
			     	#varying intercepts 
			      	#(1 | macro_region) +
			      	(1|corpus) + 
				
				offset(log_tokens_ptw), data = df)

# remove varying intercept for corpus 

mod.nb_corpus0 <- glmer.nb(irregular_tags ~ z_migration + 
			      z_literacy + z_GNI + z_education +
			      
			     	#varying intercepts 
			      	(1 | macro_region) +
			     	#(1|corpus) + 
			      	
				offset(log_tokens_ptw), data = df)

anova(mod.nb, mod.nb_corpus0) # highly significant


## plot random effects variances with confidence intervals

mod.nb_random <- estimate_grouplevel(mod.nb, type="random") # using modelbased

#write.csv(mod.nb_random, "stats/mod.nb_random.csv", row.names=F)


mod.nb_random$Group <- c("Corpus", "Corpus", "Corpus", "Region", "Region", "Region", "Region", "Region", "Region")

mod.nb_random$Level <- c("FRED", "ICE", "SBCSAE", "Africa", "Americas", "Asia", "British Isles", "Caribbean", "Oceania")

# extract data for region and corpus

mod.nb_randomR <- mod.nb_random |> filter(Group == "Region")

mod.nb_randomC <- mod.nb_random |> filter(Group == "Corpus")

# plot 

mod.nb_region <- mod.nb_randomR |> ggplot(aes(x = Level, y = Coefficient)) + 
		geom_pointrange(aes(ymin = CI_low, ymax = CI_high), color= "#3B2F5EFF",
			show.legend=T) + 
		geom_hline(yintercept = 0, linetype = 2) +
		coord_flip() +
		#ylim(NA,0.25) +
		labs(title = "Region", y = "Random effect variances", x="") + 
  		theme_minimal(base_size=12) +
		theme(axis.text.x = element_text(size = 11), axis.text.y = element_text(size = 11),  plot.title = element_text(size=12, hjust = 0.6, vjust=0.3))


mod.nb_corpus <- mod.nb_randomC |> ggplot(aes(x = Level, y = Coefficient)) +
	 	 geom_pointrange(aes(ymin = CI_low, ymax = CI_high), color= "#3B2F5EFF") +
  		 geom_hline(yintercept = 0, linetype = 2) +
		 coord_flip() +
		 labs(title = "Corpus", y = "Random effect variances", x="") + 
  		 theme_minimal(base_size=12) + # font size Arial not found
		 theme(axis.text.x = element_text(size = 11), axis.text.y = element_text(size = 11), plot.title = element_text(size=12, hjust= 0.4, vjust=0.4))


ggarrange(mod.nb_region, mod.nb_corpus, ncol=2, common.legend=F)

ggsave("pics/mod.nb_ranefwithCI.jpeg", dpi=600, unit="mm", width=180)



#####################################################################

### post-hoc analyses

# regression model with GNI as sole predictor to rule out confounding effects

modGNI.nb <- glmer.nb(irregular_tags ~ z_GNI +
	  	
		      	#varying intercepts 
			(1 | macro_region) + 
			(1|corpus) +
			     
			offset(log_tokens_ptw), data = df
			)

# check assumptions

overdisp_fun(modGNI.nb) # ratio 0.99, p-value = 0.6

check_zeroinflation(modGNI.nb) # no zeros


# look at model

summary(modGNI.nb)

## get significance of fixed effects via LRT

drop1(modGNI.nb, test="Chisq")





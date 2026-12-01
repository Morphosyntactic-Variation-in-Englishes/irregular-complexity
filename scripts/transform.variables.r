### R code to load data and implement modelling transformations for the
### subsequent regression analyses as described in Ehret, Katharina. Accepted.
### The relationship between socioeconomic variables and irregularity-based
### complexity: A corpus study of English varieties. Linguistics: An Interdisciplinary Journal of the Language Sciences.


## libraries

#library(tidyverse)


## load dataset with raw values

df <- read.csv("data/irregular_complexity_data.csv")

## apply transformations for modelling

# convert character strings to factors

df <- df %>% 
  mutate_at(c("macro_region", "language_type"), as.factor) 

# add scaled (centered and scaled) numeric variables; z-scores

df <- df %>% 
mutate(z_literacy = (literacy - mean(literacy))/sd(literacy), .after ="literacy")  

df <- df %>% 
mutate(z_education = (education - mean(education))/sd(education), .after ="education")  

df <- df %>% 
mutate(z_GNI = (GNI - mean(GNI))/sd(GNI), .after ="GNI")  

df <- df %>% 
mutate(z_migration = (migration - mean(migration))/sd(migration), .after ="migration")  


# add and transform offset variable

df <- df %>% 
mutate(log_tokens_ptw = log(total_no_tokens/1000), .after ="total_no_tokens")  



#################################################################################################

## function to measure overdispersion as implemented in check_overdispersion but with more explicit output. Taken from Bolker et al. (2017): GLMM FAQ, http://bbolker.github.io/mixedmodels-misc/glmmFAQ.html (accessed on 21 October 2025)

overdisp_fun <- function(model) {
    rdf <- df.residual(model)
    rp <- residuals(model,type="pearson")
    Pearson.chisq <- sum(rp^2)
    prat <- Pearson.chisq/rdf
    pval <- pchisq(Pearson.chisq, df=rdf, lower.tail=FALSE)
    c(chisq=Pearson.chisq,ratio=prat,rdf=rdf,p=pval)
}


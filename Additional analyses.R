# DispNet temperature dependent dispersal

# Additional analyses


# 1) Check for influence of model structure: Same meta-analysis but with all species using same simplest model and/or fit one GLMM in same model - have the data and can do this myself

# Load libraries
library(tidyverse)
library(lme4)
library(ggplot2)
library(emmeans)
library(DHARMa)
library(metafor)

# load dataset with sample sizes
d_samplesize <- read.csv(here::here("./outputs/mixedpops/Sample_sizes.csv"))


# Model formulae

## Formula for dispersal: 

formulae <- read.csv(here::here("./outputs/mixedpops/fitness.dispersal.formulas.csv"))


# Analysis of all dispersal datasets with same formula/model structure

## Dealing with mortality in dispersal assay

filter.dead = TRUE/FALSE # choose FALSE if this does not apply to your species


## load datasets and run model

d_modoutput <- NULL

for(i in c(1:nrow(formulae))){
  Genus <- formulae$Genus[i]
  species_st <- formulae$species_st[i]
  # load dataset
  d_phase2 <- read.csv(here::here(paste("./raw_data/Phase2_dispersal_", Genus, ".", species_st, ".csv", sep = "")))
  d_phase2 <- within(d_phase2, Temp.treatment <- relevel(as.factor(Temp.treatment), ref = "opt"))
  d_mods <- read.table(here::here(paste("./outputs/mixedpops/moderators_", Genus, ".", species_st, ".txt", sep = "")))
  # filter out dead individuals where appropriate
  #d_phase2 <- d_phase2 %>%
  #  { if (filter.dead) filter(., Survived == "Y") else . }
  
  # set model formula: all the same model structure but slightly different syntax
  dispersal.formula <- formulae$dispersal.formula.simple[i]
  
  # run model
  m_dispersal <- glm(dispersal.formula, family = "binomial", data = d_phase2)
  
  # save output object
  output <- summary(m_dispersal)
  
  # add to dataframe
  d_modoutput <- rbind(d_modoutput, 
                       data.frame("study" = formulae$study[i], 
                                  "Genus" = Genus, 
                                  "species" = formulae$species[i], 
                                  "Taxonomic.group" = d_mods$Taxonomic.group[1],
                                  "treatment" = rownames(output$coefficients)[2], 
                                  "OR" = output$coefficients[rownames(output$coefficients)[2], "Estimate"],
                                  "se" = output$coefficients[rownames(output$coefficients)[2], "Std. Error"],
                                  "totalN" = subset(d_samplesize, study == formulae$study[i])$Dispersal.totalN[1]),
                       data.frame("study" = formulae$study[i], 
                                  "Genus" = Genus, 
                                  "species" = formulae$species[i], 
                                  "Taxonomic.group" = d_mods$Taxonomic.group[1], 
                                  "treatment" = rownames(output$coefficients)[3], 
                                  "OR" = output$coefficients[rownames(output$coefficients)[3], "Estimate"],
                                  "se" = output$coefficients[rownames(output$coefficients)[3], "Std. Error"],
                                  "totalN" = subset(d_samplesize, study == formulae$study[i])$Dispersal.totalN[1])
                       )
  
}

# create new column (contr) to make treatment more readable
d_modoutput$contr <- str_remove(d_modoutput$treatment, ".*Temp.treatment")
d_modoutput$V <- with(d_modoutput, I(se^2))


# join with moderator dataset

mods_main_list <- list.files(path = "./outputs/mixedpops", pattern = "moderators_")

d_mods <- NULL
for(file in mods_main_list){
  name <- gsub(".txt", "", file)
  df <- read.table(paste("./outputs/mixedpops/", file, sep = ""), header = T)
  df$study <- str_sub(name, 12)
  assign(name, df)
  d_mods <- bind_rows(d_mods, df)
}


d_modoutput <- left_join(d_modoutput, d_mods, by = c("study", "Taxonomic.group"))




# meta-analytical model
##1) choose four moderators: 
### Testing biological hypotheses about what is driving dispersal: Temp variation, and Competition strength
### Testing hypotheses about methods that might influence estimate of effect size: Source, Dispersal.assay.duration
m_meta <- rma.mv(yi = OR, V = V, mods = ~contr + Temperature.variation + Competition.strength + Source + Dispersal.assay.duration, random = list(~ 1 | study, ~1|Taxonomic.group/species), data = subset(d_modoutput, V < 40000))
# excluding T. cinnabarinus and T. turkestani because of very high variance
summary(m_meta)
anova(m_meta)


## opt vs hot
m_OH_meta <- rma.mv(yi = OR, V = V, mods = ~Temperature.variation + Competition.strength + Source + Dispersal.assay.duration, random = list(~ 1 | study, ~1|Taxonomic.group/species), data = subset(d_modoutput, V < 40000 & contr == "high" | contr == "medium.high"))
# excluding T. cinnabarinus and T. turkestani because of very high variance
summary(m_OH_meta)
anova(m_OH_meta)

## opt vs cold
m_OL_meta <- rma.mv(yi = OR, V = V, mods = ~Temperature.variation + Competition.strength + Source + Dispersal.assay.duration, random = list(~ 1 | study, ~1|Taxonomic.group/species), data = subset(d_modoutput, contr == "low" | contr == "medium.low"))

summary(m_OL_meta)
anova(m_OL_meta)


# need to compare to similar model in main analysis - effects of temperature on dispersal

# 1b) Including all species in same GLMM - dispersal ~ temperature
## note: could do the same for fitness possibly but it makes much less sense because the fitness metrics are so different

dispersal_rawdata_list <- list.files(path = "./raw_data", pattern = "Phase2_dispersal_")
# remove Aphanomyces_multiple strains from list
dispersal_rawdata_list <- dispersal_rawdata_list[-2] 

d_phase2_allspp <- NULL
for(file in dispersal_rawdata_list){
  # load files
  
  df <- read.csv(paste("./raw_data/", file, sep = ""))
  name <- gsub(".csv", "", file)
  study <- str_sub(name, 18)
  
  Genus <- sub("\\..*", "", study)
  d_mods <- read.table(here::here(paste("./outputs/mixedpops/moderators_", study, ".txt", sep = "")))
  
  # convert dispersed -> num.disp, num.nondisp
  if (subset(formulae, study == str_sub(name, 18))$dispersal.formula.simple == "Dispersed ~ Temp.treatment") {
    df$Num.disp <- df$Dispersed
    df$total.N <- 1
  }
  
  if (!("Num.nondisp" %in% names(df))) {
    df$Num.nondisp <- df$total.N - df$Num.disp
  }
  
  df <- subset(df, select = c(Temp.treatment, Temp.value, Num.disp, Num.nondisp))
  df$Taxonomic.group <- d_mods$Taxonomic.group[1]
  df$species <- sub("_.*", "", study)
  df$study <- study
  
  # add to full dataset
  d_phase2_allspp <- bind_rows(d_phase2_allspp, df)
}

d_phase2_allspp <- within(d_phase2_allspp, Temp.treatment <- relevel(as.factor(Temp.treatment), ref = "opt"))
d_phase2_allspp$Temp.treatment[d_phase2_allspp$Temp.treatment == "control"] <- "low"

d_phase2_allspp <- d_phase2_allspp %>%
  rename("species_site" = "study") %>%
  left_join(d_instit)

m_trt <- glmer(cbind(Num.disp, Num.nondisp) ~ Temp.treatment + (1|Group) + (1|Taxonomic.group/species), 
               family = binomial, 
               data = d_phase2_allspp)
summary(m_trt)
drop1(m_trt, test = "Chisq")

predictedy <- as.data.frame(emmeans(m_trt, specs = ~ Temp.treatment, type = "response"))

ggplot(predictedy, aes(x = Temp.treatment, y = prob))+
  geom_bar(stat = "identity")+
  geom_errorbar(aes(ymin = asymp.LCL, ymax = asymp.UCL))+
  scale_x_discrete(limits = c("low", "medium.low", "opt", "medium.high", "high"))+
  theme_classic()

emm <- emmeans(m_trt, ~ Temp.treatment)

pairs(emm, adjust = "tukey", type = "response")


# 2) overall effect of temp on dispersal: how much does dispersal change per degree C? Overall analysis and/or separate hot and cold again
# as a function of degree C
m_tempC <- glmer(cbind(Num.disp, Num.nondisp) ~ Temp.value + (1|study) + (1|Taxonomic.group/species), family = binomial, data = d_phase2_allspp)
summary(m_tempC)
drop1(m_tempC, test = "Chisq")

predictedy.Tvalue <- as.data.frame(emmeans(m_tempC, specs = ~ Temp.value, type = "response"))

ggplot(d_phase2_allspp, aes(x = Temp.value, y = Num.disp/(Num.disp + Num.nondisp)))+
  geom_point()+
  theme_classic()

# as a function of diff from opt
opt_temp <- unique(subset(d_phase2_allspp, Temp.treatment == "opt", select = c(study, Temp.value)))
opt_temp <- opt_temp %>% 
  rename(optC = Temp.value)

d_phase2_allspp <- left_join(d_phase2_allspp, opt_temp, relationship = "many-to-many")
d_phase2_allspp$Tdiff <- with(d_phase2_allspp, Temp.value - optC)
d_phase2_allspp$absTdiff <- with(d_phase2_allspp, abs(Tdiff))
d_phase2_allspp$above.below.opt <- with(d_phase2_allspp, ifelse(Tdiff == 0, "opt", ifelse(Tdiff < 0, "cold", "hot")))

ggplot(d_phase2_allspp, aes(x = Tdiff, y = Num.disp/(Num.disp + Num.nondisp)))+
  geom_point()+
  geom_smooth(method = "loess", span = 0.8)+
  theme_classic()



ggplot(d_phase2_allspp, aes(col = above.below.opt, x = absTdiff, y = Num.disp/(Num.disp + Num.nondisp)))+
  geom_point()+
  geom_smooth(method = "glm", method.args = list(family = binomial))+
  theme_classic()

m_absdiff.cold <- glmer(cbind(Num.disp, Num.nondisp) ~ absTdiff + (1|study) + (1|Taxonomic.group/species), family = binomial, data = subset(d_phase2_allspp, above.below.opt != "hot"))
m_absdiff.hot <- glmer(cbind(Num.disp, Num.nondisp) ~ absTdiff + (1|study) + (1|Taxonomic.group/species), family = binomial, data = subset(d_phase2_allspp, above.below.opt != "cold"))

########
# model selection

library(metafor)
library(MuMIn)
# 1. Remove rows with missing data across candidate moderators
# Models must be fitted to the exact same dataset to be comparable
d_fitdisp_clean <- na.omit(subset(d_fitdispcontr, select = c(OR_dispersal, se_dispersal, species_site, Taxonomic.group, es_fitness, HILO, species, Source, Dispersal.assay.duration, Competition.strength, Temperature.variation, Tmax)))

full_model <- rma.mv(yi = OR_dispersal, 
                     V = I(se_dispersal)^2, 
                     random = list(~ 1 | species_site, ~1|Taxonomic.group/species), 
                     mods = ~es_fitness * HILO + Source + Tmax + Temperature.variation + Competition.strength + Dispersal.assay.duration, 
                     data = d_fitdisp_clean,
                     method = "ML"
)

# Generate all possible submodels ranked by AICc
candidates <- dredge(full_model, trace = 2)
head(candidates, n = 20)

head(attr(candidates, "model.calls"))
####


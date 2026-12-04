# Final Project: Effect of urbanization on the prevalence of visceral pentastomiasis in Anolis sagrei 
# PCB 6455: Biometry
# Author: Jasmine Kesselring
# --------------------------------------------------------------------------------------------------------------------------------------------------------------
# What does this script do?:
#   Tests whether site class (Natural vs. Anthropogenic) predicts the probability that an individual Anolis sagrei is infected with R. orientalis larvae.
#   Models will be designed using the following variables: 
#   Infection status (variable title = Ro_Visual), Host body size in centimeters (variable title = SVL), host sex (varible title = Sex), 
#   individual sites (variable title = Site_ID), and site pairings (variable title = Pair_ID).
#   Anoles are grouped within sites, so I've included a random intercept for site to account for non-independence.
# --------------------------------------------------------------------------------------------------------------------------------------------------------------
# Data needed:
#   Master sheet of dissected Anolis sagrei collected from peninsular Florida: 
#   https://github.com/jasminekesselring/Anole_Biometry_Practice/blob/e7b3e34fa068bff4e081f4ff617a58ba7df27c9c/Anole%20Data%20Master%20Sheet.xlsx
#   The data linked above was collected by Jasmine Kesselring during the 2026 spring and summer field season. 
#   All anoles were collected, euthanized, and dissected by Jasmine Kesselring under the appropriate permits and IACUC protocols. 
#   Anoles were collected from paired sites, with each pair containing one anthropogenic and one natural site for prevalence comparison.

# Setup --------------------------------------------------------------------------------------------------------------------------------------------------------
library(readxl)
library(dplyr)
library(ggplot2)
library(lme4)
library(bbmle)
library(optimx)

# Load and clean data ------------------------------------------------------------------------------------------------------------------------------------------
anoles <- read_excel("Anole Data Master Sheet.xlsx")

# Trim trailing spaces 
names(anoles) <- trimws(names(anoles))
names(anoles)[1] <- sub("^\ufeff", "", names(anoles)[1])

anoles <- anoles |>
  # Drop rows with no Sample_ID (blank rows in spreadsheet).
  filter(!is.na(Sample_ID), Sample_ID != "") |>
  mutate(
    # Make sure all varibles are being read as the correct class. 
    Site_Class = factor(Site_Class, levels = c("Natural", "Anthropogenic")),
    Site_ID    = factor(Site_ID),
    Sex        = factor(Sex),
    Ro_Visual  = factor(Ro_Visual, levels = c("N", "Y")),
    SVL        = as.numeric(SVL)
  ) |>
  # Drop rows with missing Ro_Visual data.
  filter(!is.na(Ro_Visual))

# Confirm the modelling columns are complete after cleaning. 
sum(is.na(anoles[, c("Ro_Visual", "SVL", "Sex", "Site_Class", "Site_ID")]))
table(anoles$Site_Class, anoles$Site_ID)

# Biological Question: Does site class (Natural vs. Anthropogenic) affect prevalence of R. orientalis? ---------------------------------------------------------
#   A random intercept for Site_ID is used because the anoles are grouped within 10 sites (5 natural, 5 anthropogenic).
#   Individuals from the same site are not independent, so a fixed-effects GLM would underestimate standard errors.
#   Why use a binomial distribution? 
#   Infection status is a binary variable (infected vs. not).
#   Why consider SVL as a variable in these models? 
#   Larger lizards eat more (and larger) prey that may carry the parasite.
#   Larger lizards are also older, so they may have had more time to accumulate infections.
#   Why consider sex as a variable in these models? 
#   The anoles are sexually dimorphic (males larger), so using sex may detect size-related exposure beyond just SVL.

prevalence1 <- glmer(Ro_Visual ~ Site_Class + (1 | Site_ID),
                    family = binomial, data = anoles, control = glmerControl(optimizer= "optimx",
                                                                             optCtrl  = list(method = "L-BFGS-B")))
prevalence2 <- glmer(Ro_Visual ~ Site_Class + SVL + (1 | Site_ID),
                    family = binomial, data = anoles, control = glmerControl(optimizer= "optimx",
                                                                             optCtrl  = list(method = "L-BFGS-B")))
prevalence3 <- glmer(Ro_Visual ~ Site_Class + SVL + Sex + (1 | Site_ID),
                    family = binomial, data = anoles, control = glmerControl(optimizer= "optimx",
                                                                             optCtrl  = list(method = "L-BFGS-B")))
prevalence4 <- glmer(Ro_Visual ~ Site_Class * SVL + Sex + (1 | Site_ID),
                    family = binomial, data = anoles, control = glmerControl(optimizer= "optimx",
                                                                             optCtrl  = list(method = "L-BFGS-B")))
# Default optimizer resulted in all models failing to converge. 
# Swapped optimizer to L-BFGS-B within optimx to allow for at least prevalence1 and prevalence2 to converge successfully. 


# Model comparison ---------------------------------------------------------------------------------------------------------------------------------------------
#   Compare models with AIC. 
#   Models prevalence3 and prevalence4 ran, but both fail to converge regardless of optimizer choice. 
#   The values for prevalence3 and prevalence4 are therefore untrustworthy. So, we'll only compare prevalence1 and prevalence2. 
AICtab(prevalence1, prevalence2)
#   Model prevalence2 has the better AIC score, and makes sense biologically.
#   Along with the consideration for site class, it's important to control for body size.
#   Larger lizards are able to eat larger prey, and eat more frequently. 
#   Large lizards are also generally older, and therefore have had more time to eat an infected prey item. 
summary(prevalence2)

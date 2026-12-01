# Final Project: Effect of urbanization on the prevalence of visceral pentastomiasis in Anolis sagrei 
# PCB 6455: Biometry
# Author: Jasmine Kesselring
# ----------------------------------------------------------------------------------------------------
# What does this script do?:
#   Tests whether site class (Natural vs. Anthropogenic) predicts the probability that an individual Anolis sagrei is infected with R. orientalis larvae.
#   Models will be designed using the following variables: 
#   Infection status (variable title = Ro_Visual), Host body size in centimeters (variable title = SVL), host sex (varible title = Sex), 
#   individual sites (variable title = Site_ID), and site pairings (variable title = Pair_ID).
#   Anoles are grouped within sites, so I've included a random intercept for site to account for non-independence.
# ----------------------------------------------------------------------------------------------------
# Data needed:
#   Master sheet of dissected Anolis sagrei collected from peninsular Florida: 
#   https://github.com/jasminekesselring/Anole_Biometry_Practice/blob/e7b3e34fa068bff4e081f4ff617a58ba7df27c9c/Anole%20Data%20Master%20Sheet.xlsx
#   The data linked above was collected by Jasmine Kesselring during the 2026 spring and summer field season. 
#   All anoles were collected, euthanized, and dissected by Jasmine Kesselring under the appropriate permits and IACUC protocols. 
#   Anoles were collected from paired sites, with each pair containing one anthropogenic and one natural site for prevalence comparison.

# Setup ----------------------------------------------------------------------------------------------
library(readxl)
library(dplyr)
library(ggplot2)
library(lme4)       
library(bbmle)      

# Load and clean ------------------------------------------------------
anoles_raw <- read_excel("Anole Data Master Sheet.xlsx")

anoles <- anoles_raw |>
  mutate(across(where(is.character), trimws)) |> # Trimming to avoid duplicating factor levels caused by trailing spaces. 
  filter(!is.na(Sample_ID), Sample_ID != "") |> # Dropping blank rows in excel. 
  mutate( 
    Sex        = factor(Sex), # Correcting factors to ensure models are measuring levels appropriately.
    Site_ID    = factor(Site_ID),
    Pair_ID    = factor(Pair_ID),
    Site_Class = factor(Site_Class, levels = c("Natural", "Anthropogenic")),
    Ro_Visual  = factor(Ro_Visual,  levels = c("N", "Y")),
    SVL        = as.numeric(SVL)
  )

# Final Project: Effect of urbanization on the prevalence of visceral pentastomiasis in Anolis sagrei 
# PCB 6455: Biometry
# Author: Jasmine Kesselring
# --------------------------------------------------------------------------------------------------------------------------------------------------------------
# What does this script do?:
#   Tests whether site class (Natural vs. Anthropogenic) predicts the probability that an individual Anolis sagrei is infected with R. orientalis larvae.
#   Models will be designed using the following variables: 
#   Infection status (variable title = Ro_Visual), Host body size in centimeters (variable title = SVL), host sex (variable title = Sex), 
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

# Load and clean data ------------------------------------------------------------------------------------------------------------------------------------------
anoles <- read_excel("Anole Data Master Sheet.xlsx")

# Trim trailing spaces 
names(anoles) <- trimws(names(anoles))
names(anoles)[1] <- sub("^\ufeff", "", names(anoles)[1])

anoles <- anoles |>
  # Drop rows with no Sample_ID (blank rows in spreadsheet).
  filter(!is.na(Sample_ID), Sample_ID != "") |>
  mutate(
    # Make sure all variables are being read as the correct class. 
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
#   Why does site class matter when considering risk of infection? 
#   If anthropogenic sites have higher odds of infection, there's an increased risk that accidental human movement of anoles may contribute to parasite spread. 
#   If natural sites have higher odds of infection, then threatened definitive snake hosts that predate on the anoles may be at higher risk of infection. 
#   Regardless, the intermediate host dynamics of A. sagrei are understudied and warrant investigation from a snake conservation perspective. 
#   A random intercept for Site_ID is used because the anoles are grouped within 10 sites (5 natural, 5 anthropogenic).
#   Individuals from the same site are not independent, so a fixed-effects GLM would underestimate standard errors.
#   If the groupings were to be treated as 90+ independent observations, the sample size would be inflated and the CIs will be narrower than is accurate. 
#   Why use a binomial distribution? 
#   Infection status is a binary variable (infected vs. not).
#   Why consider SVL as a variable in these models? 
#   Larger lizards eat more (and larger) prey that may carry the parasite.
#   Larger lizards are also older, so they may have had more time to accumulate infections.
#   Why consider sex as a variable in these models? 
#   The anoles are sexually dimorphic (males larger), so using sex may detect size-related exposure beyond just SVL.

prevalence1 <- glmer(Ro_Visual ~ Site_Class + (1 | Site_ID),
                     family = binomial, data = anoles)
prevalence2 <- glmer(Ro_Visual ~ Site_Class + SVL + (1 | Site_ID),
                     family = binomial, data = anoles)
prevalence3 <- glmer(Ro_Visual ~ Site_Class + SVL + Sex + (1 | Site_ID),
                     family = binomial, data = anoles)
prevalence4 <- glmer(Ro_Visual ~ Site_Class * SVL + Sex + (1 | Site_ID),
                     family = binomial, data = anoles)

# Model comparison ---------------------------------------------------------------------------------------------------------------------------------------------
#   Compare models with AIC. 
AICtab(prevalence1, prevalence2, prevalence3, prevalence4)
#   AICtab:
#   prevalence4  0.0  (6 df)
#   prevalence2  0.4  (4 df)
#   prevalence3  2.2  (5 df)
#   prevalence1 24.8  (3 df)
#   Models prevalence4 (dAIC = 0.0) and prevalence2 (dAIC = 0.4) have the low AIC scores, with prevalence4 being only slightly stronger. 
#   Although prevalence4 has the lower score, we will keep prevalence2. The values are close enough to justify sticking with the simpler model. 
#   This model (prevalence2) also is justified biologically. Along with the consideration for site class, it's important to control for body size. 
summary(prevalence2)
#   Standard deviation of the random effect (Site_ID) is 0.54 (var = 0.29), meaning that sites reasonably differ in odds of infection. 
#   This supports the inclusion of Site ID as a random effect rather than treating each lizard as an individual observation. 
#   The high intercept-SVL correlation (-0.97) is structural (the intercept is extrapolated to SVL = 0) and does not affect the SVL slope or the odds ratios.

# Estimates (original scale) and confidence intervals ----------------------------------------------------------------------------------------------------------
#   Default profile CIs failed with this model fit. We will swap to Wald CIs instead. 
exp(confint(prevalence2, method = "Wald"))
#   The odds ratio for anthropogenic sites is about 0.304 (95% CIs 0.108 - 0.859).
#   This means that infection odds are roughly 70% lower in anthropogenic sites. 
#   In terms of SVL, the odds ratio is about 3.39 (95% CIs 2.05 - 5.60). 
#   This means that each additional centimeter of body length multiplies infection odds by about 3.4. 
#   This is justified biologically. Larger lizards are able to eat larger prey, and eat more frequently. 
#   Large lizards are also generally older, and therefore have had more time to eat an infected prey item. 

# Predicted infection probability at possible SVLs by site class -----------------------------------------------------------------------------------------------
#   Finding changes in predicted infection probability in SVLs from 4 to 6 cm, within each site class.
#   The SVL slope is constant on the log-odds scale, but the probability-scale change depends on baseline prevalence (higher at natural sites).
grid <- expand.grid(
  SVL        = c(4, 5, 6),
  Site_Class = factor(c("Natural", "Anthropogenic"),
                      levels = c("Natural", "Anthropogenic"))
)
grid$prob <- predict(prevalence2, newdata = grid, re.form = NA, type = "response")
grid

natural <- grid$prob[grid$SVL == 6 & grid$Site_Class == "Natural"] -
                      grid$prob[grid$SVL == 4 & grid$Site_Class == "Natural"]
anthropogenic <- grid$prob[grid$SVL == 6 & grid$Site_Class == "Anthropogenic"] -
                      grid$prob[grid$SVL == 4 & grid$Site_Class == "Anthropogenic"]
natural
anthropogenic
#   At natural sites, predicted infection probability rises by about 12.9 percentage points from 4cm to 6cm. 
#   At anthropogenic sites, predicted infection probability rises by only about 4.4 percentage points from 4cm to 6cm. 

# Model check: binned observed vs. predicted -------------------------------------------------------------------------------------------------------------------
anoles$fitted <- predict(prevalence2, type = "response")

check <- anoles |>
  mutate(bin = ntile(fitted, 10)) |>
  group_by(bin) |>
  summarise(mean_pred = mean(fitted),
            obs_prop  = mean(Ro_Visual == "Y"),
            n         = n(),
            .groups   = "drop")
check

sum(anoles$Ro_Visual == "Y")          # observed infections
sum(fitted(prevalence2))              # expected infections 
#   Binned observed proportions track the 1:1 line reasonably where infections occur (top bin: 0.21 observed vs 0.18 predicted).
#   The two lowest bins hold 184 lizards with zero observed infections, which is consistent with low predicted probabilities. 
#   Low prevalence gives little signal in that range.
#   Observed infections (41) are close to the predicted infections (40.05242). 
#   Overall, the model is well fitted.

# Figure: Predicted probability across SVL, by site class ------------------------------------------------------------------------------------------------------
grid2 <- expand.grid(
  SVL        = seq(min(anoles$SVL, na.rm = TRUE), max(anoles$SVL, na.rm = TRUE), length = 100),
  Site_Class = factor(c("Natural", "Anthropogenic"), levels = c("Natural", "Anthropogenic"))
)
p <- predict(prevalence2, newdata = grid2, re.form = NA, type = "link", se.fit = TRUE)
#   Warning message may appear: "se.fit computation uses an approximation to estimate the sampling distribution of the parameters".
#   This is expected; The predict structure doesn't have an exact closed-form standard error.
#   It ignores uncertainty in the random-effect variance (which re.form = NA already excludes from the prediction anyway).
#   For a binomial GLMM with a fixed random intercept dropped from the prediction, the approximation is reasonable.
#   AI was used to help identify and explain this warning. 

grid2$prob <- plogis(p$fit)
grid2$lwr  <- plogis(p$fit - 1.96 * p$se.fit)
grid2$upr  <- plogis(p$fit + 1.96 * p$se.fit)

ggplot(grid2, aes(x = SVL, y = prob, fill = Site_Class)) +
  geom_jitter(data = anoles,
              aes(x = SVL, y = as.integer(Ro_Visual == "Y"), color = Site_Class),
              inherit.aes = FALSE,
              height = 0.04, width = 0.01, alpha = 0.7, size = 0.8) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = 0.3) +
  geom_line(data = grid2 |> filter(Site_Class == "Anthropogenic"),
            color = "darkcyan", linewidth = 1) +
  geom_line(data = grid2 |> filter(Site_Class == "Natural"),
            color = "red", linewidth = 1) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(x = "Snout-vent length (cm)",
       y = "Probability of R. orientalis infection",
       fill = "Site class", color = "Site class",
       caption = "Band = 95% CI for population-level predictions; points jittered for visibility.") +
  theme_minimal()

# Citations, R version, and package versions----------------------------------------------------------------------------------------------------------------------------------------
citation()
citation("lme4")
citation("bbmle")
citation("dplyr")
citation("ggplot2")
citation("readxl")
sessionInfo()

# AI use declaration----------------------------------------------------------------------------------------------------------------------------------------------------------------
#   Artificial intelligence declaration: The use of artificial intelligence for this assignment was employed for assistance with the following tasks: 
#   Code debugging, figure beautification, interpreting some statistical outputs (e. g. ORs, CIs), and for checking model calibration. 
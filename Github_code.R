#Naomi Brunjes
#n.brunjes@uq.edu.au

#Fishing power in the east coast deep-water line fishery and 
#its influence on Bar cod catches (1999-2024)

####--Packages--####
library(dplyr)
library(ggplot2)
library(boot)
library(emmeans)
library(tidyr)
library(lme4)
library(grid)
library(gridExtra)
library(outliers)
library(plotly)
library(car)
library(tidyverse)
library(scales)
library(viridis)
library(patchwork)
library(broom.mixed)
library(flextable)


#--Filtering ------------------
data <- read.csv(file = "XX.csv", header=TRUE)
barcoddata <- subset(data, XX %in% c("Banded Rockcod", "Cod - bar"))
rm(data)

barcoddata <- subset(barcoddata, Year <= 2024)

length(unique(barcoddata$AuthorityChainNumber)) 
length(unique(trimws(as.character(barcoddata$AuthorityChainNumber))))

grid_weights <- barcoddata %>%
  group_by(Grid) %>%
  summarise(total_weight = sum(RetainedWholeWeightDerived, na.rm = TRUE)) %>%
  arrange(desc(total_weight)) %>%
  mutate(cum_prop = cumsum(total_weight) / sum(total_weight))
top_grids <- grid_weights %>%
  filter(cum_prop <= 0.95) %>%
  pull(Grid)
barcoddata <- barcoddata %>% filter(Grid %in% top_grids)

active_vessels <- barcoddata %>%
  group_by(AuthorityChainNumber) %>%
  summarise(n_years = n_distinct(Year)) %>%
  filter(n_years > 2) %>%
  pull(AuthorityChainNumber)
barcoddata <- barcoddata %>%
  filter(AuthorityChainNumber %in% active_vessels)

#--Dataset structure ------------------
str(barcoddata_filtered)
barcoddata_filtered$Year <- as.factor(barcoddata_filtered$Year)
barcoddata_filtered$FishingStartDateMonthNumber <- as.factor(barcoddata_filtered$FishingStartDateMonthNumber)
barcoddata_filtered$Grid <- as.factor(barcoddata_filtered$Grid)
barcoddata_filtered$BoatMark <- as.factor(barcoddata_filtered$BoatMark)
barcoddata_filtered$AuthorityChainNumber <- as.factor(barcoddata_filtered$AuthorityChainNumber)
barcoddata_filtered$StartDate <- as.Date(barcoddata_filtered$StartDate, format = "%d/%m/%Y")
str(barcoddata_filtered)

#--Pre-model exploration/filtering ------------------

sum(bcdat_copy$RetainedWholeWeightDerived == 0, na.rm = TRUE)
sum(is.na(bcdat_copy$RetainedWholeWeightDerived))

table(bcdat_copy$Year)
table(bcdat_copy$FishingStartDateMonthNumber)
table(bcdat_copy$Grid)
table(bcdat_copy$ElecReels)
table(bcdat_copy$Sounder)
table(bcdat_copy$BraidedLine)

range(bcdat_copy$RetainedWholeWeightDerived)
h <- ggplot(bcdat_copy, aes(x = Year, y = (RetainedWholeWeightDerived))) +
  geom_point(size = 1) +
  xlab("Time") + ylab("Catch (kg)")
plot <- ggplot(bcdat_copy, aes(x = Year, y = RetainedWholeWeightDerived,
                               text = paste0(
                                 "Year: ", Year,
                                 "<br>Catch: ", RetainedWholeWeightDerived, " kg",
                                 "<br>Boat mark: ", BoatMark,
                                 "<br>Authority chain: ", AuthorityChainNumber,
                                 "<br>Grid: ", Grid,
                                 "<br>Month: ", FishingStartDateMonthNumber))) +
  geom_point(size = 1) +
  xlab("Time") +
  ylab("Catch (kg)")
ggplotly(plot, tooltip = "text")

##### Outliers #####
bcdat_copy <- bcdat_copy %>%
  mutate(order = seq(1:nrow(bcdat_copy)))

multi_dotplot <- function(filename, Xvar, Yvar){
  filename %>%
    ggplot(aes(x = {{Xvar}})) +
    geom_point(aes(y = {{Yvar}})) +
    theme_bw() +
    coord_flip() +
    labs(x = "Order of Data")}

p1 <- multi_dotplot(bcdat_copy, order, RetainedWholeWeightDerived)
p2 <- multi_dotplot(bcdat_copy, order, Grid)
p3 <- multi_dotplot(bcdat_copy, order, AuthorityChainNumber)
p4 <- multi_dotplot(bcdat_copy, order, Year)
p5 <- multi_dotplot(bcdat_copy, order, FishingStartDateMonthNumber)

grid.arrange(p1, p2, p3, p4, p5, nrow = 3)

grubbs.test(bcdat_copy$RetainedWholeWeightDerived, type = 10) 

##### Normality and homogeneity of dependent variables #####
bcdat_copy %>% ggplot(aes(RetainedWholeWeightDerived)) +
  geom_freqpoly(bins = 20) +
  labs(x = "Barcod caught", y = "Frequency") +
  theme(panel.border = element_rect(colour = "black", fill=NA, size = 1))
ggplot(bcdat_copy, aes(x = RetainedWholeWeightDerived)) +
  geom_freqpoly(bins = 20) +
  scale_x_log10() +
  labs(x = "Banded Rockcod catch (kg, log scale)",
       y = "Frequency") +
  theme_classic()

shapiro.test(bcdat_copy$RetainedWholeWeightDerived)

#### Homogeneity ####
ggplot(bcdat_copy, aes(x = factor(Year), y = RetainedWholeWeightDerived)) +
  geom_boxplot(outlier.alpha = 0.3) +
  scale_y_log10() +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Year", y = "Catch (kg, log scale)")

bcdat_copy %>%
  dplyr::group_by(Year) %>%
  dplyr::summarise(
    records = dplyr::n(),
    vessels = dplyr::n_distinct(AuthorityChainNumber),
    fishing_days = dplyr::n_distinct(AuthorityChainNumber, StartDate),
    .groups = "drop")
bcdat_copy %>%
  dplyr::count(Year, AuthorityChainNumber) %>%
  dplyr::group_by(Year) %>%
  dplyr::mutate(prop = n / sum(n)) %>%
  dplyr::ungroup() %>%
  dplyr::filter(Year == 1999) %>%
  dplyr::arrange(desc(prop))

ggplot(bcdat_copy, aes(x = factor(FishingStartDateMonthNumber), y = RetainedWholeWeightDerived)) +
  geom_boxplot(outlier.alpha = 0.3) +
  scale_y_log10() +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "Year", y = "Catch (kg, log scale)")

bcdat_copy %>%
  dplyr::group_by(Year) %>%
  dplyr::summarise(
    n = dplyr::n(),
    gear_0 = sum(ElecReels == 0, na.rm = TRUE),
    gear_1 = sum(ElecReels == 1, na.rm = TRUE),
    gear_NA = sum(is.na(ElecReels)),
    .groups = "drop")

#### Colinearity ####
gear_data <- bcdat_copy[, c("Sounder", "ElecReels", "BraidedLine")]
cor(gear_data, use = "pairwise.complete.obs")

vif_model <- lm(log(RetainedWholeWeightDerived) ~ Sounder + ElecReels + BraidedLine, data = bcdat_copy)
car::vif(vif_model)

#### Interactions ####

ggplot(bcdat_copy, aes(x = FishingStartDateMonthNumber,
                       y = RetainedWholeWeightDerived,
                       colour = factor(is.na(ElecReels)))) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(x = "Month", y = "Catch (kg)", colour = "Electric reels") +
  theme_classic()
gplot(bcdat_copy, aes(x = FishingStartDateMonthNumber,
                       y = RetainedWholeWeightDerived,
                       colour = factor(is.na(BraidedLine)))) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(x = "Month", y = "Catch (kg)", colour = "Braided line") +
  theme_classic()
ggplot(bcdat_copy, aes(x = FishingStartDateMonthNumber,
                       y = RetainedWholeWeightDerived,
                       colour = factor(is.na(Sounder)))) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(x = "Month", y = "Catch (kg)", colour = "Sounder") +
  theme_classic()


#--Add lunar-------------------------------

lunardat <- read.csv("X.csv")
str(lunardat)
lunardat <- lunardat %>% mutate(Date = as.Date(date, format = "%d/%m/%Y"))

lunar_filtered <- lunardat %>%
  filter(Date >= as.Date("1997-01-01") & Date <= as.Date("2025-12-31"))
colnames(lunar_filtered)[7]  <- "StartDate" 


bcdat_copy <- left_join(bcdat_copy, lunar_filtered, by = "StartDate")
bcdat_copy <- subset(bcdat_copy, select = c("Year", "FishingStartDateMonthNumber",
                                            "Grid", "BoatMark", "AuthorityChainNumber",
                                            "RetainedWholeWeightDerived", "GPS",
                                            "Sounder", "Transducer", "BraidedLine",
                                            "LureJigs", "LightsGlow", "CircleHooks",
                                            "ChemHooks", "ElecReels", "DressFlash", 
                                            "StartDate", "lunar", "lunar_adv_7_days")) 

rm(lunar_filtered, lunardat)
#--Simulate missing gear uptake data------------------
bcdat_copy$Year <- as.numeric(as.character(bcdat_copy$Year))
set.seed(123) 

simulate_gear_adoption <- function(data, gear_col, mean_year, sd_year) {
  data$BoatMark <- trimws(toupper(as.character(data$BoatMark)))
  unique_boats <- unique(data$BoatMark)
  uptake_years <- data.frame(BoatMark = unique_boats,
                             uptake_year = round(rnorm(length(unique_boats), 
                                                       mean = mean_year, 
                                                       sd = sd_year)),
                             stringsAsFactors = FALSE)
  min_year <- min(data$Year, na.rm = TRUE)
  max_year <- max(data$Year, na.rm = TRUE)
  uptake_years$uptake_year <- pmax(pmin(uptake_years$uptake_year, max_year), min_year)
  uptake_years$BoatMark <- trimws(toupper(as.character(uptake_years$BoatMark)))
  data <- left_join(data, uptake_years, by = "BoatMark")
  if (!(gear_col %in% names(data))) {
    data[[gear_col]] <- NA}  
  to_fill <- is.na(data[[gear_col]])  
  data[[gear_col]] <- ifelse(is.na(data[[gear_col]]),
                             ifelse(data$Year >= data$uptake_year, 1, 0),
                             data[[gear_col]])
  data$uptake_year <- NULL
  return(data)}

gear_params <- data.frame(gear = c("GPS", "Sounder", "Transducer", "BraidedLine",
                                   "CircleHooks", "ElecReels"),
                          mean = c(X),
                          sd =   c(X),
                          stringsAsFactors = FALSE)

for (i in 1:nrow(gear_params)) {
  gear_name <- gear_params$gear[i]
  mean_year <- gear_params$mean[i]
  sd_year <- gear_params$sd[i]
  print(paste("Processing:", gear_name)) 
  bcdat_copy_simulated <- simulate_gear_adoption(
    data = bcdat_copy,
    gear_col = gear_name,
    mean_year = mean_year,
    sd_year = sd_year)}



#--Datasets for comparison------------------

bcdat_copy_survey <- bcdat_copy %>%
  group_by(BoatMark) %>% 
  filter(any(if_any(all_of(gear_cols), ~ !is.na(.x)))) %>% 
  ungroup()

n_distinct(bcdat_copy_survey$BoatMark)
#####--validating--#################
bcdat_copy$Year_num <- as.numeric(as.character(bcdat_copy$Year))

model_validate <- 
  lmer(log(RetainedWholeWeightDerived) ~ factor(Year) +
         Grid + FishingStartDateMonthNumber +
         (1 | AuthorityChainNumber) +
         (1 | AuthorityChainNumber:Year_num) +
         Sounder + BraidedLine + ElecReels,
       data = bcdat_copy)
summary(model_validate)

model_sounder <- lmer(log(RetainedWholeWeightDerived) ~ factor(Year) +
                        Grid + FishingStartDateMonthNumber +
                        AuthorityChainNumber +
                        Sounder,
                      data = bcdat_copy)
model_braided <- lmer(log(RetainedWholeWeightDerived) ~ factor(Year) +
                        Grid + FishingStartDateMonthNumber +
                        AuthorityChainNumber +
                        BraidedLine,
                      data = bcdat_copy)
model_electric <- lmer(log(RetainedWholeWeightDerived) ~ factor(Year) +
                         Grid + FishingStartDateMonthNumber +
                         AuthorityChainNumber +
                         ElecReels,
                       data = bcdat_copy)


data.frame(
  Model = c("Sounder", "Braided line", "Electric reels"),
  N = c(nobs(model_sounder), nobs(model_braided), nobs(model_electric)),
  AIC = c(AIC(model_sounder), AIC(model_braided), AIC(model_electric)),
  BIC = c(BIC(model_sounder), BIC(model_braided), BIC(model_electric)))

gear_effects <- bind_rows(
  tidy(model_sounder, effects = "fixed") %>% filter(term == "Sounder"),
  tidy(model_braided, effects = "fixed") %>% filter(term == "BraidedLine"),
  tidy(model_electric, effects = "fixed") %>% filter(term == "ElecReels"))
gear_effects

gear_effects %>%
  mutate(
    Percent_effect = (exp(estimate) - 1) * 100,
    Lower95 = (exp(estimate - 1.96 * std.error) - 1) * 100,
    Upper95 = (exp(estimate + 1.96 * std.error) - 1) * 100)

with(bcdat_copy, table(Year, Sounder, useNA = "ifany"))
with(bcdat_copy, table(Year, BraidedLine, useNA = "ifany"))
with(bcdat_copy, table(Year, ElecReels, useNA = "ifany"))
with(bcdat_copy, table(AuthorityChainNumber, ElecReels))

bcdat_copy |>
  dplyr::group_by(AuthorityChainNumber) |>
  dplyr::summarise(n_records = dplyr::n(),
                   gear_states = dplyr::n_distinct(ElecReels),
                   .groups = "drop") |>
  dplyr::count(gear_states)

#--Model 1 reference-------------------------------

model1 <- glm(log(RetainedWholeWeightDerived) ~ factor(Year) +
                Grid + FishingStartDateMonthNumber,
              data = bcdat_copy)


par(mfrow = c(2, 2))
plot(model1)
par(mfrow = c(1, 1))


hist(residuals(model1), breaks = 30, xlab = "Residuals")
qqnorm(residuals(model1))
qqline(residuals(model1), col = "red") 
plot(fitted(model1), residuals(model1), xlab = "Fitted values", ylab = "Residuals")
abline(h = 0, lty = 2)
boxplot(residuals(model1) ~ bcdat_copy$Year, las = 2, xlab = "Year", ylab = "Residuals")
boxplot(residuals(model1) ~ bcdat_copy$Grid, las = 2, xlab = "Grid", ylab = "Residuals")
plot(cooks.distance(model1), type = "h", ylab = "Cook's distance", xlab = "Observation", main = "Influential observations")

nobs(model1) 
AIC(model1) 
deviance(model1) 

annual_cpue_m1 <- emmeans(model1, ~ factor(Year), 
                          weights = "proportional", 
                          data = bcdat_copy)
annual_results_m1 <- as.data.frame(annual_cpue_m1)
annual_results_m1$CPUE <- exp(annual_results_m1$emmean)
annual_results_m1$Lower <- exp(annual_results_m1$lower.CL)
annual_results_m1$Upper <- exp(annual_results_m1$upper.CL)
annual_results_m1[, c("Year", "CPUE", "Lower", "Upper")]

ggplot(annual_results_m1, aes(x = as.numeric(as.character(Year)), y = CPUE)) +
  geom_ribbon(aes(ymin = Lower, ymax = Upper),
              fill = "grey80", alpha = 0.3) +
  geom_line(colour = "black", linewidth = 0.7) +
  geom_point(colour = "black", size = 1.2) +
  scale_x_continuous(breaks = seq(1999, 2025, 3),
                     expand = expansion(mult = c(0.01, 0.02))) +
  scale_y_continuous(expand = expansion(mult = c(0.01, 0.06))) +
  theme_classic(base_size = 12) +
  labs(x = "Year", y = expression("Standardised catch (kg boat"^{-1}*"-day"^{-1}*")"))



#--Model 2 lunar-------------------------------

model2 <- glm(log(RetainedWholeWeightDerived) ~ factor(Year) +
                Grid + FishingStartDateMonthNumber+
                lunar + lunar_adv_7_days,
              data = bcdat_copy)

par(mfrow = c(2, 2))
plot(model2)
par(mfrow = c(1, 1))


hist(residuals(model2), breaks = 30, xlab = "Residuals")
qqnorm(residuals(model2))
qqline(residuals(model2), col = "red") 
plot(fitted(model2), residuals(model2), xlab = "Fitted values", ylab = "Residuals")
abline(h = 0, lty = 2)
boxplot(residuals(model2) ~ bcdat_copy$Year, las = 2, xlab = "Year", ylab = "Residuals")
boxplot(residuals(model2) ~ bcdat_copy$Grid, las = 2, xlab = "Grid", ylab = "Residuals")
plot(cooks.distance(model2), type = "h", ylab = "Cook's distance", xlab = "Observation", main = "Influential observations")

nobs(model2) 
AIC(model2) 
deviance(model2) 
summary(model2) 

annual_cpue_m2 <- emmeans(model2, ~ factor(Year), 
                          weights = "proportional", 
                          data = bcdat_copy)
annual_results_m2 <- as.data.frame(annual_cpue_m2)
annual_results_m2$CPUE <- exp(annual_results_m2$emmean)
annual_results_m2$Lower <- exp(annual_results_m2$lower.CL)
annual_results_m2$Upper <- exp(annual_results_m2$upper.CL)
annual_results_m2[, c("Year", "CPUE", "Lower", "Upper")]


AIC(model1, model2)
anova(model1, model2, test = "F")

cpue_comparison <- merge(annual_results_m1[, c("Year", "CPUE", "Lower", "Upper")],
                         annual_results_m2[, c("Year", "CPUE", "Lower", "Upper")],
                         by = "Year", suffixes = c("_M1", "_M2"))
round(cpue_comparison, 2)


#--Model 3 vessel -------------------------------


model3 <- glm(log(RetainedWholeWeightDerived) ~ factor(Year) +
                Grid + FishingStartDateMonthNumber +
                AuthorityChainNumber,
              data = bcdat_copy)

par(mfrow = c(2, 2))
plot(model3)
par(mfrow = c(1, 1))

hist(residuals(model3), breaks = 30, xlab = "Residuals")
qqnorm(residuals(model3))
qqline(residuals(model3), col = "red") 
plot(fitted(model3), residuals(model3), xlab = "Fitted values", ylab = "Residuals")
abline(h = 0, lty = 2)
boxplot(residuals(model3) ~ bcdat_copy$Year, las = 2, xlab = "Year", ylab = "Residuals")
boxplot(residuals(model3) ~ bcdat_copy$Grid, las = 2, xlab = "Grid", ylab = "Residuals")
plot(cooks.distance(model3), type = "h", ylab = "Cook's distance", xlab = "Observation", main = "Influential observations")

nobs(model3) 
AIC(model3) 
annual_cpue_m3 <- emmeans(model3, ~ factor(Year), 
                          weights = "proportional", 
                          nuisance = "AuthorityChainNumber",
                          data = bcdat_copy)
annual_results_m3 <- as.data.frame(annual_cpue_m3)
annual_results_m3$CPUE <- exp(annual_results_m3$emmean)
annual_results_m3$Lower <- exp(annual_results_m3$lower.CL)
annual_results_m3$Upper <- exp(annual_results_m3$upper.CL)
annual_results_m3[, c("Year", "CPUE", "Lower", "Upper")]



#--Model 4 vessel X year interaction -------------------------------
model4 <- lmer(log(RetainedWholeWeightDerived) ~ factor(Year) +
                 Grid + FishingStartDateMonthNumber +
                 (1 | AuthorityChainNumber)+
                 (1 | AuthorityChainNumber:Year_num),
               data = bcdat_copy)

par(mfrow = c(2, 2))
plot(model4)
par(mfrow = c(1, 1))

hist(residuals(model4), breaks = 30, xlab = "Residuals")
qqnorm(residuals(model4))
qqline(residuals(model4), col = "red")
plot(fitted(model4), residuals(model4), xlab = "Fitted values", ylab = "Residuals")
abline(h = 0, lty = 2)
boxplot(residuals(model4) ~ bcdat_copy$Year, las = 2, xlab = "Year", ylab = "Residuals")
boxplot(residuals(model4) ~ bcdat_copy$Grid, las = 2, xlab = "Grid", ylab = "Residuals")
lot(cooks.distance(model4), type = "h", ylab = "Cook's distance", xlab = "Observation", main = "Influential observations")

nobs(model4)
AIC(model4) 

annual_cpue_m4 <- emmeans(model4, ~ factor(Year), 
                          weights = "proportional", 
                          data = bcdat_copy)
annual_results_m4 <- as.data.frame(annual_cpue_m4)
annual_results_m4$CPUE <- exp(annual_results_m4$emmean)
annual_results_m4$Lower <- exp(annual_results_m4$lower.CL)
annual_results_m4$Upper <- exp(annual_results_m4$upper.CL)
annual_results_m4[, c("Year", "CPUE", "Lower", "Upper")]



#--Plot so far -------------------------------

annual_results_m1 <- annual_results_m1 %>%
  mutate(Year = as.numeric(as.character(Year)))
annual_results_m3 <- annual_results_m3 %>%
  mutate(Year = as.numeric(as.character(Year)))
cpue_all <- bind_rows(mutate(annual_results_m1, Model = "Reference"),
                      mutate(annual_results_m3, Model = "Vessel"))

m1to4<- 
  ggplot(cpue_all, aes(x = Year, y = CPUE, colour = Model, group = Model)) +
  geom_ribbon(aes(ymin = Lower, ymax = Upper, fill = Model), alpha = 0.10, colour = NA) +
  geom_line(linewidth = 0.6) +
  geom_point(size = 1) +
  scale_x_continuous(breaks = seq(1999, 2024, 3), expand = expansion(mult = c(0.02, 0.02))) +
  scale_y_continuous(expand = expansion(mult = c(0.007, 0))) +
  theme_classic(base_size = 12) +
  labs(x = "Year", y = expression("Standardised catch (kg boat"^{-1} * "-day"^{-1} * ")"),
       colour = "Model", fill = "Model")+
  theme(legend.position = c(0.8, 0.80),
        legend.background = element_rect(fill = "white", colour = "black"),
        legend.title = element_text(size = 10), legend.text = element_text(size = 7),
        text = element_text(size = 10),
        axis.ticks.x = element_blank(),
        panel.grid.major = element_line(colour = "grey90", linewidth = 0.2),
        panel.grid.minor = element_line(colour = "grey95", linewidth = 0.2),
        axis.text.x = element_text(angle = 45, hjust = 1))
m1to4

####--Calculating fishing power from survey responses--####

survey_gearincrease <- read.csv("X.CSV")
head(survey_gearincrease)


survey_gearincrease_step1 <- survey_gearincrease %>%
  mutate(across(Braided.line:Autopilot,
                ~ ifelse(is.na(.x), 

survey_gearincrease_summary <- survey_gearincrease_step1 %>%
  summarise(across(Braided.line:Autopilot,
                   list(mean = ~ mean(.x, na.rm = TRUE),
                        sd = ~ sd(.x, na.rm = TRUE),
                        #SE = ~ (.x, na.rm = TRUE),
                        ln_effect = ~ log(mean(.x, na.rm = TRUE)),
                        ln_sd = ~ (log(mean(.x, na.rm = TRUE)) / mean(.x, na.rm = TRUE)) *sd(.x, na.rm = TRUE),
                        cv = ~ sd(.x, na.rm = TRUE) / mean(.x, na.rm = TRUE))))



uptakedf <- read.csv("X")


uptakedf_step4 <- uptakedf %>%
  select(-Average, -CPUE) %>% 
  mutate(across(-Year,
                ~ .x + 1)) 


uptakedf_step5 <- uptakedf_step4 %>%
  mutate(across(-Year,
                ~ log(.x / .x[Year == ]))) 

uptakedf_step6 <- uptakedf_step5 %>%
  select(Year,
         Braided.line, Lures.and.jigs, Lights.and.glowsticks, Circle.hooks,
         Electric.reels, Sounder, GPS, Transducer) %>%
  mutate(
    Braided.line = Braided.line * survey_gearincrease_summary$Braided.line_ln_effect,
    Lures.and.jigs = Lures.and.jigs * survey_gearincrease_summary$Lures.and.jigs_ln_effect,
    Lights.and.glowsticks = Lights.and.glowsticks * survey_gearincrease_summary$Lights.and.glow_ln_effect,
    Circle.hooks = Circle.hooks * survey_gearincrease_summary$Circle.hooks_ln_effect,
    Electric.reels = Electric.reels * survey_gearincrease_summary$Electric.reels_ln_effect,
    Sounder = Sounder * survey_gearincrease_summary$Sounder_ln_effect,
    GPS = GPS * survey_gearincrease_summary$GPS_ln_effect,
    Transducer = Transducer * survey_gearincrease_summary$Transducer_ln_effect)

uptakedf_step7 <- uptakedf_step6 %>%
  mutate(across(-Year, exp))

uptakedf_step8 <- uptakedf_step6 %>%
  mutate(Combined_FP = exp(Braided.line + Lures.and.jigs + Lights.and.glowsticks +
                             Circle.hooks + Electric.reels + Sounder + GPS + Transducer),
         Combined_FP_percent = (Combined_FP - 1) * 100, 
         MIT_FP = exp(Braided.line + Electric.reels + Sounder),
         MIT_FP_percent = (MIT_FP - 1) * 100) %>%
  select(Year, Combined_FP, Combined_FP_percent,MIT_FP, MIT_FP_percent)

uptakedf_step9 <- uptakedf_step6 %>%
  mutate(FP_BES = exp(Braided.line + Electric.reels + Sounder),
         Relative_FP_1999 = FP_BES / FP_BES[Year == 1999])


Relative1999_FP_2024 <- uptakedf_step9 %>%
  filter(Year == 2024) %>%
  pull(Relative_FP_1999)
Relative1999_FP_2024 

allgears_Relative1980_FP_2024 <- uptakedf_step8 %>%
  filter(Year == 2024) %>%
  pull(Combined_FP)
allgears_Relative1980_FP_2024 

topgears_Relative1980_FP_2024 <- uptakedf_step8 %>%
  filter(Year == 2024) %>%
  pull(MIT_FP)
topgears_Relative1980_FP_2024 


##### Bootstrap uncertainty #####

set.seed(123)
n_boot <- 5000 
gear_vars <- c("Braided.line", "Electric.reels", "Sounder")

calculate_FP_both <- function(survey_data) {
  survey_step1 <- survey_data %>%
    mutate(across(all_of(gear_vars), ~ ifelse(is.na(.x), NA, 1 + .x / 100)))
  mean_effects <- survey_step1 %>%
    summarise(across(all_of(gear_vars), ~ mean(.x, na.rm = TRUE)))
  log_effects <- log(as.numeric(mean_effects[1, ]))
  log_FP <- uptakedf_step5 %>%
    transmute(Year, log_FP = Braided.line * log_effects[1] +
                Electric.reels * log_effects[2] + Sounder * log_effects[3])
  fp_1999 <- exp(log_FP$log_FP[log_FP$Year == 2024] - log_FP$log_FP[log_FP$Year == 1999])
  fp_2000 <- exp(log_FP$log_FP[log_FP$Year == 2024] - log_FP$log_FP[log_FP$Year == 2000])
  c(FP_1999 = fp_1999, FP_2000 = fp_2000)}

FP_point_both <- calculate_FP_both(survey_gearincrease)

FP_boot_both <- replicate(n_boot, {
  boot_sample <- survey_gearincrease[sample(seq_len(nrow(survey_gearincrease)),
                                            size = nrow(survey_gearincrease),
                                            replace = TRUE),,drop = FALSE]
  calculate_FP_both(boot_sample)})

FP_bootstrap_both_summary <- data.frame(Reference = c("1999", "2000"),
                                        Estimate = as.numeric(FP_point_both),
                                        Bootstrap_SE = c(sd(FP_boot_both["FP_1999", ], na.rm = TRUE),
                                                         sd(FP_boot_both["FP_2000", ], na.rm = TRUE)),
                                        Lower_95 = c(quantile(FP_boot_both["FP_1999", ], 0.025, na.rm = TRUE),
                                                     quantile(FP_boot_both["FP_2000", ], 0.025, na.rm = TRUE)),
                                        Upper_95 = c(quantile(FP_boot_both["FP_1999", ], 0.975, na.rm = TRUE), 
                                                     quantile(FP_boot_both["FP_2000", ], 0.975, na.rm = TRUE)))
print(FP_bootstrap_both_summary)



#--Model 5 Fishing power index (1999 ref- 2.38) -------------------------------

FP_dataset_byyr <- uptakedf_step9 %>%
  select(Year, FP = FP_BES, Relative = Relative_FP_1999) %>%
  filter(!is.na(Year) & !is.na(Relative))
FP_dataset_byyr$Year <- as.factor(FP_dataset_byyr$Year)
bcdat_copy$Year <- as.factor(bcdat_copy$Year)

range(as.numeric(as.character(FP_dataset_byyr$Year)))
FP_dataset_byyr <- FP_dataset_byyr %>%
  filter(as.numeric(as.character(Year)) >= 1999,
         as.numeric(as.character(Year)) <= 2024)

bcdat_copy <- bcdat_copy %>%
  left_join(FP_dataset_byyr %>% select(Year, Relative), by = "Year")
head(bcdat_copy)


model5 <- glm(log(RetainedWholeWeightDerived) ~ factor(Year) +
                Grid + FishingStartDateMonthNumber +
                AuthorityChainNumber +
                offset(log(Relative)),
              data = bcdat_copy)

par(mfrow = c(2, 2))

hist(residuals(model5), breaks = 30, xlab = "Residuals")
qqnorm(residuals(model5))
qqline(residuals(model5), col = "red") 
plot(fitted(model5), residuals(model5), xlab = "Fitted values", ylab = "Residuals")
abline(h = 0, lty = 2)
boxplot(residuals(model5) ~ bcdat_copy$Year, las = 2, xlab = "Year", ylab = "Residuals")
boxplot(residuals(model5) ~ bcdat_copy$Grid, las = 2, xlab = "Grid", ylab = "Residuals")
plot(cooks.distance(model5), type = "h", ylab = "Cook's distance", xlab = "Observation", main = "Influential observations")



par(mfrow = c(1, 1))

nobs(model5) 
AIC(model5) 

FP_offset <- Relative1999_FP_2024  

annual_cpue_m5 <- emmeans(model5, ~ factor(Year), 
                          weights = "proportional", 
                          at = list(Relative = FP_offset), 
                          nuisance = "AuthorityChainNumber", 
                          data = bcdat_copy)

annual_results_m5 <- as.data.frame(annual_cpue_m5)

annual_results_m5_relative <- annual_results_m5 %>%
  mutate(
    CPUE = exp(emmean),
    Lower = exp(lower.CL),
    Upper = exp(upper.CL)) %>%
  mutate(
    Relative_CPUE = CPUE / mean(CPUE),
    Lower = Lower / mean(CPUE),
    Upper = Upper / mean(CPUE))
annual_results_m5_relative %>%
  mutate(
    Relative_CPUE = round(Relative_CPUE, 3),
    Lower = round(Lower, 1),
    Upper = round(Upper, 1),
    Relative_CPUE = sprintf("%.3f (%.1f–%.1f)", Relative_CPUE, Lower, Upper)
  ) %>%
  select(Year, Relative_CPUE)

annual_results_m5_relative

annual_results_m5$CPUE <- exp(annual_results_m5$emmean)
annual_results_m5$Lower <- exp(annual_results_m5$lower.CL)
annual_results_m5$Upper <- exp(annual_results_m5$upper.CL)
annual_results_m5[, c("Year", "CPUE", "Lower", "Upper")]



#--Final plot: 1999 ref - mod-1:5 -------------------------------

p1_df <- annual_results_m1 %>% select(Year, CPUE, Lower, Upper) %>% mutate(model = "Reference")
p3_df <- annual_results_m3 %>% select(Year, CPUE, Lower, Upper) %>% mutate(model = "Vessel")
p5_df <- annual_results_m5 %>% select(Year, CPUE, Lower, Upper) %>% mutate(model = "Fishing power offset")

all_models_df <- bind_rows(
  p1_df %>% mutate(Year = as.character(Year)),
  p3_df %>% mutate(Year = as.character(Year)),
  p5_df %>% mutate(Year = as.character(Year))) %>%
  mutate(Year = factor(Year, levels = sort(unique(as.numeric(Year)))),
         model = factor(model, levels = c("Reference", "Vessel", "Fishing power offset")))

model_cols <- c("Reference" = "firebrick1", "Vessel" = "royalblue2",
                "Fishing power offset" = "lightblue1")

FPplot_stableavg <- ggplot(all_models_df, aes(x = Year, y = CPUE, colour = model, group = model)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 0.9) +
  scale_colour_manual(values = model_cols) +
  scale_x_discrete(breaks = levels(all_models_df$Year)[seq(1, nlevels(all_models_df$Year), by = 3)]) +
  labs(x = "Year", y = expression("Standardised catch (kg boat"^{-1} * "-day"^{-1} * ")"),
       colour = "Model") +
  theme_classic() +
  theme(text = element_text(size = 10),
        legend.title = element_text(size = 10),
        legend.text = element_text(size = 7),
        panel.grid.major = element_line(colour = "grey90", linewidth = 0.1),
        panel.grid.minor = element_line(colour = "grey90", linewidth = 0.1),
        legend.position = c(0.92, 0.92),
        legend.justification = c(0.95, 0.95),
        legend.background = element_rect(colour = "black"),
        axis.text.x = element_text(angle = 45, hjust = 1))

FPplot_stableavg



install.packages("readxl")
library(readxl)
library(plm)
library(lmtest)
library(sandwich)
library(readxl)
library(dplyr)

# setting working directory and uploading the excel sheet

setwd("/Users/aleksandra/Desktop/AE PROJECT 5G")

mcidata <- read_excel("MCI_Data_2024_new.xlsx", sheet = "Index Scores")

View(mcidata)

# Cleaning and standardizing the column names - making them consistent and easier to work with. 
colnames(mcidata)

colnames(mcidata) <- gsub(" ", "_", colnames(mcidata))
colnames(mcidata) <- gsub("-", "_", colnames(mcidata))
colnames(mcidata) <- gsub("\\(|\\)|%", "", colnames(mcidata))


names(mcidata)[names(mcidata) == "5G_Population_Coverage"] <- "FiveG_Population_Coverage"
names(mcidata)[names(mcidata) == "4G_Population_Coverage"] <- "FourG_Population_Coverage"
names(mcidata)[names(mcidata) == "3G_Population_Coverage"] <- "ThreeG_Population_Coverage"
names(mcidata)[names(mcidata) == "2G_Population_Coverage"] <- "TwoG_Population_Coverage"

# Counting the missing values. Filtering the dataset so that only the rows from the year 2021 or later are kept (the earlier years dont include the data on 5G coverage)

sum(is.na(mcidata$FiveG_Population_Coverage))
summary(mcidata$FiveG_Population_Coverage)
mcidata <- mcidata %>% filter(Year >= 2021)
sum(is.na(mcidata$FiveG_Population_Coverage)) # 0 missing values

# Formatting into panel data

pdata <- pdata.frame(mcidata, index = c("Country", "Year"))

general_formula <- FiveG_Population_Coverage ~ Infrastructure + Affordability +
  Consumer_Readiness + Network_coverage + Network_performance +
  Mobile_data_affordability + Handset_affordability + Mobile_Ownership +
  Basic_Skills + Local_Relevance + Mobile_download_speeds +
  Mobile_upload_speeds + Device_affordability + School_Life_Expectancy +
  Mobile_Social_Media_Penetration + Locally_developed_apps_per_person +
  Digital_Language_Support

# Fixed Effects model
fe_model <- plm(general_formula, data = pdata, model = "within")

# Random Effects model
re_model <- plm(general_formula, data = pdata, model = "random")

# Summary of the models
summary(fe_model)
summary(re_model)

# Hausman Specification Test
# H0: Random effects
# H1: Fixed effects

hausman_test <- phtest(fe_model, re_model)
print(hausman_test) # Failing to reject the null hypothesis - random effects is preffered. 

# General-to-Specific Model Selection
# Using p-values to remove the least significnat variables.

re_model <- plm(general_formula, data = pdata, model = "random")
summary(re_model)

#it is also my general model (used later for comparison)

general_model <- plm(general_formula, data = pdata, model = "random")

# About 68% of the variability in the dependent variable is explained by the model.
# Mobile_upload_speeds has the hisghest p-value. 

re_model <- plm(FiveG_Population_Coverage ~ Infrastructure + Affordability +
  Consumer_Readiness + Network_coverage + Network_performance +
  Mobile_data_affordability + Handset_affordability + Mobile_Ownership +
  Basic_Skills + Local_Relevance + Mobile_download_speeds + Device_affordability + School_Life_Expectancy +
  Mobile_Social_Media_Penetration + Locally_developed_apps_per_person +
  Digital_Language_Support, data = pdata, model = "random")
summary(re_model)

# School_Life_Expectancy has the highest p-value. 

re_model <- plm(FiveG_Population_Coverage ~ Infrastructure + Affordability +
                  Consumer_Readiness + Network_coverage + Network_performance +
                  Mobile_data_affordability + Handset_affordability + Mobile_Ownership +
                  Basic_Skills + Local_Relevance + Mobile_download_speeds + Device_affordability +
                  Mobile_Social_Media_Penetration + Locally_developed_apps_per_person +
                  Digital_Language_Support, data = pdata, model = "random")
summary(re_model)

# Mobile_Ownership has the highest p-value.

re_model <- plm(FiveG_Population_Coverage ~ Infrastructure + Affordability +
                  Consumer_Readiness + Network_coverage + Network_performance +
                  Mobile_data_affordability + Handset_affordability +
                  Basic_Skills + Local_Relevance + Mobile_download_speeds + Device_affordability +
                  Mobile_Social_Media_Penetration + Locally_developed_apps_per_person +
                  Digital_Language_Support, data = pdata, model = "random")
summary(re_model)

# Consumer_readiness has the highest p-value.

re_model <- plm(FiveG_Population_Coverage ~ Infrastructure + Affordability + Network_coverage + Network_performance +
                  Mobile_data_affordability + Handset_affordability +
                  Basic_Skills + Local_Relevance + Mobile_download_speeds + Device_affordability +
                  Mobile_Social_Media_Penetration + Locally_developed_apps_per_person +
                  Digital_Language_Support, data = pdata, model = "random")
summary(re_model)

# Mobile_Social_Media_Penetration has the highest p-value. Basic_skills is significant now. 

re_model <- plm(FiveG_Population_Coverage ~ Infrastructure + Affordability + Network_coverage + Network_performance +
                  Mobile_data_affordability + Handset_affordability +
                  Basic_Skills + Local_Relevance + Mobile_download_speeds + Device_affordability + Locally_developed_apps_per_person +
                  Digital_Language_Support, data = pdata, model = "random")
summary(re_model)

# Digital_Language_Support has the highest p-value.

re_model <- plm(FiveG_Population_Coverage ~ Infrastructure + Affordability + Network_coverage + Network_performance +
                  Mobile_data_affordability + Handset_affordability +
                  Basic_Skills + Local_Relevance + Mobile_download_speeds + Device_affordability + Locally_developed_apps_per_person, data = pdata, model = "random")
summary(re_model)

# Locally_developed_apps_per_person has the highest p-value.

re_model <- plm(FiveG_Population_Coverage ~ Infrastructure + Affordability + Network_coverage + Network_performance +
                  Mobile_data_affordability + Handset_affordability +
                  Basic_Skills + Local_Relevance + Mobile_download_speeds + Device_affordability, data = pdata, model = "random")
summary(re_model)

# Local_relevance has the highest p-value.

re_model <- plm(FiveG_Population_Coverage ~ Infrastructure + Affordability + Network_coverage + Network_performance +
                  Mobile_data_affordability + Handset_affordability +
                  Basic_Skills + Mobile_download_speeds + Device_affordability, data = pdata, model = "random")
summary(re_model)

# Interaction term between Infrastructure and Handset_affordability. Why?

# Infrastructure provides the foundation fro mobile internet access, while handset affordability influences whether
# people can access that infrastructure. The effectiveness of infrastructure depend on how afordable the handsets are.
# I am centering the variables to reduce multicollinearity between main and interaction terms. 

pdata$Infrastructure_c <- as.numeric(scale(panel_data$Infrastructure, center = TRUE, scale = FALSE))
pdata$Handset_affordability_c <- as.numeric(scale(panel_data$Handset_affordability, center = TRUE, scale = FALSE))

pdata$Interaction <- pdata$Infrastructure_c * pdata$Handset_affordability_c

final_model <- plm(FiveG_Population_Coverage ~ Infrastructure + Affordability + Network_coverage + Network_performance +
                     Mobile_data_affordability + Handset_affordability +
                     Basic_Skills + Mobile_download_speeds + Device_affordability + Interaction, data = pdata, model = "random")
summary(final_model)

# Diagnostic Tests for the finla model

# Heteroskedasticity - Breush Pagan test
# H0: Homoskedasticity
# H1: Heteroskedasticity

bptest(final_model) # evidence of heteroskedasticity

# Serial correlation - Panel Breusch–Godfrey Test
# H0: No serial correlation
# H1: Serial correlation
pbgtest(final_model) # errors autocorrelated


# Cross-sectional dependence
# H0: Cross-sectional independence
# H1: Cross-sectional dependence

pcdtest(final_model, test = "cd")

# Robust Standard Error using the Driscoll-Kraay method
coeftest(final_model, vcov = vcovSCC(final_model, type = "HC0"))


library(stargazer)

stargazer(general_model, final_model,
          type = "text",
          title = "Comparison of general and final model",
          column.labels = c("General Panel Data Model", "Final Panel Data Model"),
          keep.stat = c("n", "rsq", "adj.rsq"),
          digits = 3)

# PLOTS AND VISUALIZATIONS

library(ggplot2)

ggplot(panel_data, aes(x = Year, y = FiveG_Population_Coverage, group = Region, color = Region)) +
  geom_line(alpha = 0.5) +
  theme_minimal() +
  labs(title = "5G Coverage Trends by Country", y = "% Population Covered")

library(dotwhisker)
library(broom)

tidy_model <- tidy(final_model, conf.int = TRUE, vcov = vcovSCC(final_model, type = "HC0"))

dwplot(tidy_model) +
  theme_minimal() +
  labs(title = "Coefficient Plot (Final Model with Robust SEs)",
       x = "Coefficient Estimate", y = "")

summary(panel_data$Region)
unique(panel_data$Region)

install.packages("rnaturalearthdata")
library(rnaturalearth)
library(sf)
library(dplyr)
library(ggplot2)


# Load world map with country boundaries
world <- ne_countries(scale = "medium", returnclass = "sf")

# Define regions manually
world$Region <- NA
world$Region[world$continent == "Africa" & world$subregion != "Northern Africa"] <- "Sub-Saharan Africa"
world$Region[world$continent == "Africa" & world$subregion == "Northern Africa"] <- "Middle East & North Africa"
world$Region[world$continent == "Asia" & world$subregion %in% c("Southern Asia")] <- "South Asia"
world$Region[world$continent == "Asia" & world$subregion %in% c("South-Eastern Asia", "Eastern Asia")] <- "East Asia & Pacific"
world$Region[world$continent == "Europe" | world$subregion == "Central Asia"] <- "Europe & Central Asia"
world$Region[world$subregion %in% c("Caribbean", "South America", "Central America")] <- "Latin America & Caribbean"
world$Region[world$continent == "North America" & world$name != "Mexico"] <- "North America"

# Plot it
ggplot(world) +
  geom_sf(aes(fill = Region), color = "gray40") +
  scale_fill_viridis_d(na.value = "white") +
  labs(title = "World Regions Used in Analysis", fill = "Region") +
  theme_minimal()


# 5G population coverage in 2023

library(dplyr)


coverage_2023 <- panel_data %>%
  filter(Year == 2023) %>%
  group_by(Region) %>%
  summarise(avg_5G_coverage = mean(FiveG_Population_Coverage, na.rm = TRUE))

View(coverage_2023)


world_merged <- left_join(world, coverage_2023, by = "Region")

library(ggplot2)

ggplot(world_merged) +
  geom_sf(aes(fill = avg_5G_coverage), color = "white") +
  scale_fill_viridis_c(option = "plasma", na.value = "grey90") +
  labs(title = "5G Population Coverage by Region (2023)",
       fill = "Avg 5G Coverage (%)") +
  theme_minimal()

# line plot to show how 5G Population Coverage changes over time for each of 7 regions.

install.packages("cli", type = "source")

coverage_trends <- panel_data %>%
  group_by(Region, Year) %>%
  summarise(avg_5G_coverage = mean(FiveG_Population_Coverage, na.rm = TRUE)) %>%
  ungroup()

ggplot(coverage_trends, aes(x = Year, y = avg_5G_coverage, color = Region)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  labs(
    title = "5G Population Coverage Over Time by Region",
    x = "Year",
    y = "Average 5G Coverage (%)",
    color = "Region"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    axis.title = element_text(size = 12)
  )







# Different libaries used and loading them
library(tidyverse)
library(janitor)
library(knitr)
library(kableExtra)


# Lodinf the dataset in here  
ArmedForces <- read_csv("ArmedForcesRanks_1.csv")


# For cleaning the data
ArmedForcesClean <- ArmedForces %>%
  filter(!is.na(Frequency), !is.na(Rank))


# Doing this to make that each case be one soldier only
ArmedForcesSoldiers <- ArmedForcesClean %>%
  uncount(Frequency)


# Filtering them by gender 
# First female Table

FemaleTable <- ArmedForcesSoldiers %>%
  filter(Sex == "Female") %>%

  # For organizing by branch and rank
  tabyl(Branch, Rank) %>%

  # Finding the total 
  adorn_totals(where = c("row", "col")) %>%

  # Finding the percentage 
  adorn_percentages(denominator = "all") %>%

  # Roudning them to the last 2 decimal points
  adorn_pct_formatting(digits = 2) %>%

  # For the frequency counts
  adorn_ns(position = "front") %>%

  # Making the table format better (Naming the rows and colmns) 
  adorn_title(
    placement = "combined",
    row_name = "Military Branch",
    col_name = "Rank"
  ) %>%

  # Createing the table
  kable(
    caption = "Female Active Duty Personnel by Branch and Rank"
  ) %>%

  kableExtra::kable_styling(
    bootstrap_options = c("striped", "condensed"),
    font_size = 12
  )


# Filtering them by gender 
# The Male Table

MaleTable <- ArmedForcesSoldiers %>%
  filter(Sex == "Male") %>%

  # For organizing by branch and rank
  tabyl(Branch, Rank) %>%

  # Finding the total 
  adorn_totals(where = c("row", "col")) %>%

  # Finding the percentage 
  adorn_percentages(denominator = "all") %>%

  # Roudning them to the last 2 decimal points
  adorn_pct_formatting(digits = 2) %>%

  # For the frequency counts
  adorn_ns(position = "front") %>%

  # Making the table format better (Naming the rows and colmns) 
  adorn_title(
    placement = "combined",
    row_name = "Military Branch",
    col_name = "Rank"
  ) %>%

  # Createing the table
  kable(
    caption = "Male Active Duty Personnel by Branch and Rank"
  ) %>%

  kableExtra::kable_styling(
    bootstrap_options = c("striped", "condensed"),
    font_size = 12
  )

# Reading them in 
FemaleTable

MaleTable



# ==========================================
# Assignment 3.2 - Diamonds Summary Table
# ==========================================

# Different libaries used and loading them
library(tidyverse)
library(ggplot2)
library(knitr)
library(kableExtra)

# Loading the dataset in here  
data("diamonds")

# Finding all the stats and info needed by color
DiamondsSummary <- diamonds %>%
  group_by(color) %>%
  summarize(
    Count = n(),
    Minimum = min(price),
    Quintile1 = quantile(price, 0.20),
    Quintile2 = quantile(price, 0.40),
    Median = median(price),
    Quintile3 = quantile(price, 0.60),
    Quintile4 = quantile(price, 0.80),
    Maximum = max(price),
    Mean = mean(price),
    SD = sd(price)
  )

# Making the table format better (Naming the rows and colmns) 
DiamondsTable <- DiamondsSummary %>%
  kable(
    caption = "Diamond Price Summary Statistics by Color",
    digits = 2,
    col.names = c(
      "Color",
      "Count",
      "Minimum",
      "1st Quintile",
      "2nd Quintile",
      "Median",
      "3rd Quintile",
      "4th Quintile",
      "Maximum",
      "Mean",
      "Standard Deviation"
    )
  ) %>%
  kableExtra::kable_styling(
    bootstrap_options = c("striped", "condensed"),
    font_size = 12
  )

# Reading the table
DiamondsTable



# ==========================================
# Assignment 3.2 - Palmer Penguins
# Regression Summary Table
# ==========================================

# Different libaries used and loading them
library(tidyverse)
library(palmerpenguins)
library(knitr)
library(kableExtra)

# Loading the dataset in here  
data("penguins")

#Making sure the only adelie penguins are there and removing rows that don't have info

AdeliePenguins <- penguins %>%
  filter(
    species == "Adelie",
    !is.na(body_mass_g),
    !is.na(bill_length_mm),
    !is.na(bill_depth_mm),
    !is.na(flipper_length_mm),
    !is.na(sex),
    !is.na(island)
  ) %>%
  
  # Changing the variable name for better readibilty 
  rename(
    body_mass = body_mass_g,
    bill_len = bill_length_mm,
    bill_dep = bill_depth_mm,
    flipper_len = flipper_length_mm
  )

# Creating the regression model
penguinModel <- lm(
  formula = body_mass ~ bill_len + bill_dep +
    flipper_len + sex + island,
  data = AdeliePenguins
)

# Saving the info
PenguinModelOutput <- summary(penguinModel)

# Making the table format better (Naming the rows and colmns) 
PenguinTable <- PenguinModelOutput$coefficients %>%
  kable(
    caption = "Regression Coefficients for Adelie Penguin Body Mass",
    col.names = c(
      "Estimate",
      "Std. Error",
      "t-value",
      "p-value"
    ),
    digits = c(2, 2, 2, 4)
  ) %>%
  kableExtra::kable_styling(
    bootstrap_options = c("striped", "condensed"),
    font_size = 12
  )

# Reading the table
PenguinTable



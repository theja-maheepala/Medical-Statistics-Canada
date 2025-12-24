install.packages(c("readxl", "ggplot2", "dplyr"))

library(ggplot2)
require(shiny)

#----------------------- Create the data for population summery---------------------
years <- 1980:2025  
total_population <- c(24515667, 24819915 ,25116942,	25366451,
                      25607053, 25842116 ,26100278,	26446601,
                      26791747, 27276781 ,27691138,	28037420,
                      28371264, 28684764 ,29000663,	29302311,	
                      29610218, 29905948 ,30155173,	30401286,
                      30685730, 31020855 ,31359199,	31642461,
                      31938807, 32242732 ,32571193,	32888886,
                      33247298, 33630069 ,34005902,	34339221,
                      34713395, 35080992 ,35434066, 35704498,
                      36110803, 36545075 ,37072620,	37618495,
                      38028638, 38239864 ,38950132,	40049088,
                      41262329, 41651653)

# --------------------------Create a data frame-------------------------------------
pop_data <- data.frame(Year = years, Population = total_population)

# --------------------------Create the line graph-----------------------------------
ggplot(pop_data, aes(x = Year, y = Population)) +
  geom_line(color = "blue", size = 1) +
  geom_point(color = "blue", size = 2) +
  labs(title = "Total Population Over Time (1980-2025)",
       x = "Year",
       y = "Total Population") +
  scale_y_continuous(labels = scales::comma) +
  theme_minimal()

#-------------- Population total in 2025--------------------------------------------
population2025 <- 41651653
cat("Population :", population2025)

# ------------- Population growth rate ---------------------------------------------

pop_2024 <- 41262329  
pop_2025 <- 41651653  


growth_rate <- ((pop_2025 - pop_2024) / pop_2024) * 100

cat("Population growth rate from 2024 to 2025:", round(growth_rate, 2), "%\n")

#---------------- Median Age in 2025-----------------------------------------------
median2025 <- 40.6
cat("Median Age :", median2025)


#---------------- Life Tables & Life Table Functions---------------------------------

library(readxl)

#--------------- Read Excel file for males----------------------------------------------
life_table <- read_excel("C:\\Users\\kemer\\OneDrive\\Desktop\\Medical statistics\\Life tables - Male.xlsx",
                         sheet = "Sheet1")

#--------------- Select only Age Group, lx, and ex----------------------------
library(dplyr)

df_selected_male <- life_table %>% 
  select(`Age Group`, lx, ex)

age_order <- c(
  "0", "1-4", "5-9", "10-14", "15-19", "20-24", "25-29",
  "30-34", "35-39", "40-44", "45-49", "50-54", "55-59",
  "60-64", "65-69", "70-74", "75-79", "80-84", "85-89",
  "90-94", "95-99", "100-104", "105-109", "110+"
)
df_selected$`Age Group` <- factor(df_selected$`Age Group`,
                                  levels = age_order,
                                  ordered = TRUE)
ggplot(df_selected, aes(x = `Age Group`, y = lx, group = 1)) +
  geom_line(color = "blue",size = 1.2) +
  geom_point(color = "blue",size = 2) +
  labs(title = "Life Table Visualization / Survivorship Curve (lx) in 2023",
       x = "Age Group", y = "survivors") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#--------------- Read Excel file for females----------------------------------------------
life_table_Female <- read_excel("C:\\Users\\kemer\\OneDrive\\Desktop\\Medical statistics\\Life tables - Female.xlsx",
                         sheet = "Sheet1")

#--------------- Select only Age Group, lx, and ex----------------------------


df_selected_female <- life_table_Female %>% 
  select(`Age Group`, lx, ex)

age_order <- c(
  "0", "1-4", "5-9", "10-14", "15-19", "20-24", "25-29",
  "30-34", "35-39", "40-44", "45-49", "50-54", "55-59",
  "60-64", "65-69", "70-74", "75-79", "80-84", "85-89",
  "90-94", "95-99", "100-104", "105-109", "110+"
)
df_selected_female$`Age Group` <- factor(df_selected_female$`Age Group`,
                                  levels = age_order,
                                  ordered = TRUE)
ggplot(df_selected_female, aes(x = `Age Group`, y = lx, group = 1)) +
  geom_line(color = "pink",size = 1.2) +
  geom_point(color = "pink",size = 2) +
  labs(title = "Life Table Visualization / Survivorship Curve (lx) for female in 2023",
       x = "Age Group", y = "survivors") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#--------------- Read Excel file for total----------------------------------------------
life_table_total <- read_excel("C:\\Users\\kemer\\OneDrive\\Desktop\\Medical statistics\\Life tables -Total.xlsx",
                         sheet = "Sheet1")

#--------------- Select only Age Group, lx, and ex----------------------------

df_selected_total <- life_table_total %>% 
  select(`Age Group`, lx, ex)

age_order <- c(
  "0", "1-4", "5-9", "10-14", "15-19", "20-24", "25-29",
  "30-34", "35-39", "40-44", "45-49", "50-54", "55-59",
  "60-64", "65-69", "70-74", "75-79", "80-84", "85-89",
  "90-94", "95-99", "100-104", "105-109", "110+"
)
df_selected_total$`Age Group` <- factor(df_selected_total$`Age Group`,
                                  levels = age_order,
                                  ordered = TRUE)
ggplot(df_selected_total, aes(x = `Age Group`, y = lx, group = 1)) +
  geom_line(color = "yellow",size = 1.2) +
  geom_point(color = "yellow",size = 2) +
  labs(title = "Life Table Visualization / Survivorship Curve (lx)",
       x = "Age Group", y = "survivors") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#----------------------- Life Expectancy in Canada------------------------------------------
#Read Excel file for Life Expectancy
life_table <- read_excel("C:\\Users\\kemer\\OneDrive\\Desktop\\Medical statistics\\Life Expectancy in Canada.xlsx",
                         sheet = "Sheet1")
Life_Expectancy <- life_table %>%
  select(Year, Female, Male, Total)  
library(tidyr)
# Filter Life_Expectancy for every 5 years
Life_Expectancy_5yr <- Life_Expectancy %>%
  filter(Year %% 5 == 0 | Year == 2023) # keeps years divisible by 5 (1970, 1975, ...)

# Transform to long format for bars
df_long <- Life_Expectancy_5yr %>%
  pivot_longer(cols = c(Female, Male),
               names_to = "Gender",
               values_to = "Life_Expectancy")

# Create the plot
ggplot() +
  # Bars for Male and Female
  geom_col(data = df_long,
           aes(x = factor(Year), y = Life_Expectancy, fill = Gender),
           position = "dodge") +
  # Line for Total
  geom_line(data = Life_Expectancy_5yr,
            aes(x = factor(Year), y = Total, group = 1),
            color = "gray", size = 1.2) +
  geom_point(data = Life_Expectancy_5yr,
             aes(x = factor(Year), y = Total),
             color = "gray", size = 2) +
  # Colors and remove legend title
  scale_fill_manual(values = c("Female" = "pink", "Male" = "blue"),
                    name = "") +
  # Labels
  labs(x = "Year",
       y = "Life Expectancy (years)",
       title = "Life Expectancy in Canada ") +
  # Theme changes
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "bottom")


#--------------- Read Excel file for population pyramid----------------------------------------------
life_table_pyramid <- read_excel("C:\\Users\\kemer\\OneDrive\\Desktop\\Medical statistics\\population size for pyramid.xlsx",
                         sheet = "Sheet1")

#--------------- Select only Age Group, lx, and ex----------------------------

df_selected_pyramid <- life_table_pyramid %>%
  select(Year, `Age Group`, Female, Male)
age_order <- c(
  "0", "1-4", "5-9", "10-14", "15-19", "20-24", "25-29",
  "30-34", "35-39", "40-44", "45-49", "50-54", "55-59",
  "60-64", "65-69", "70-74", "75-79", "80-84", "85-89",
  "90-94", "95-99", "100-104", "105-109", "110+"
)
df_selected_pyramid$`Age Group` <- factor(df_selected_total$`Age Group`,
                                        levels = age_order,
                                        ordered = TRUE) 


#--------------- Read Excel file for Rates----------------------------------------------
life_table_rates<- read_excel("C:\\Users\\kemer\\OneDrive\\Desktop\\Medical statistics\\Rates.xlsx",
                                 sheet = "Sheet1")

#-----------------For CDR---------------------------------------------------------------
df_selected_CDR <- life_table_rates %>%
  select(Year, `Death Rate`)

#-----------------For CBR---------------------------------------------------------------
df_selected_CBR <- life_table_rates %>%
  select(Year, `Birth Rate`)

#-----------------For TFR---------------------------------------------------------------
df_selected_TFR <- life_table_rates %>%
  select(Year, `Fertility Rate`)



ggplot(df_selected_CDR, aes(x = Year, y = `Death Rate`)) +
  geom_line(size = 1.2, color = "red") +
  geom_point(size = 2, color = "red") +
  labs(title = "Crude Death Rate per 1000 People",
       x = "Year",
       y = "Death Rate (per 1000)") +
  theme_minimal()

ggplot(df_selected_CBR, aes(x = Year, y = `Birth Rate`)) +
  geom_line(size = 1.2, color = "blue") +
  geom_point(size = 2, color = "blue") +
  labs(title = "Crude Birth Rate per 1000 People",
       x = "Year",
       y = "Birth Rate (per 1000)") +
  theme_minimal()

ggplot(df_selected_TFR, aes(x = Year, y = `Fertility Rate`)) +
  geom_line(size = 1.2, color = "green4") +
  geom_point(size = 2, color = "green4") +
  labs(title = "Total Fertility Rate",
       x = "Year",
       y = "TFR (children per woman)") +
  theme_minimal()


#--------------- Read Excel file for Rates----------------------------------------------
life_table_ratesIMR<- read_excel("C:\\Users\\kemer\\OneDrive\\Desktop\\Medical statistics\\IMR.xlsx",
                              sheet = "Sheet1")
df_selected_IMR <- life_table_ratesIMR %>%
  select(Year,imr)
df_selected_IMR

ggplot(df_selected_IMR, aes(x = Year, y = imr)) +
  geom_line(size = 1.2, color = "yellow") +
  geom_point(size = 2, color = "yellow") +
  labs(title = "Infant Mortality Rate",
       x = "Year",
       y = " Infant Mortality Rate(Per 1000 Live Births)") +
  theme_minimal()

#---------------------------Population Growth-----------------------------------------------
#--------------- Read Excel file for PGR----------------------------------------------
life_table_PGR<- read_excel("C:\\Users\\kemer\\OneDrive\\Desktop\\Medical statistics\\Pupulation Growth Rate.xlsx",
                                 sheet = "Sheet1")
df_selected_PGR <- life_table_PGR %>%
  select(Year,PGR)
df_selected_PGR

ggplot(df_selected_PGR, aes(x = Year, y = PGR*100)) +
  geom_line(size = 1, color = "#4682B4") +
  geom_point(size = 0.7, color = "#4682B4") +
  labs(title = "Infant Mortality Rate",
       x = "Year",
       y = " Ppulation Growth Rate") +
  theme_minimal()

#----------------------------Stacked bar chart-------------------------------------------
life_table_Urban_Rural<- read_excel("C:\\Users\\kemer\\OneDrive\\Desktop\\Medical statistics\\Urban Rural Data.xlsx",
                            sheet = "Sheet1")
df_selected_Urban_Rural <- life_table_Urban_Rural %>%
  select(Year,Rural,Urban)
df_selected_Urban_Rural

library(tidyr)

# ---- FILTER DATA FOR 5-YEAR INTERVALS + INCLUDE 2024 ----
df_plot <- df_selected_Urban_Rural %>%
  filter(Year %% 4 == 0 | Year == 2024)

# ---- CONVERT TO LONG FORMAT FOR STACKED BAR ----
df_long <- df_plot %>%
  pivot_longer(cols = c("Rural", "Urban"),
               names_to = "Area",
               values_to = "Population")

# ---- PLOT: STACKED BAR CHART ----
ggplot(df_long, aes(x = factor(Year), y = Population, fill = Area)) +
  geom_bar(stat = "identity") +
  labs(title = "Urban vs Rural Population ",
       x = "Year",
       y = "Population",
       fill = "Area") +
  theme_minimal(base_size = 14)

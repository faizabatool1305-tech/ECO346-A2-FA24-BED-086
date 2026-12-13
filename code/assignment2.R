
# ECO346 Assignment 2
# Registration: FA24-BED-086
# Focus Country: Germany

# Load required packages

library(tidyverse)
library(ggrepel)
library(patchwork)
library(slider)
library(mFilter)

# Import datasets directly from teacher's repository

wdi <- read_csv(
  "https://raw.githubusercontent.com/rafi-amiruddin/DVTE/main/data/wdi_multi.csv"
)

countries <- read_csv(
  "https://raw.githubusercontent.com/rafi-amiruddin/DVTE/main/data/countries.csv"
)

mpd <- read_csv(
  "https://raw.githubusercontent.com/rafi-amiruddin/DVTE/main/data/mpd2023.csv"
)

# Check dataset dimensions

dim(wdi)
dim(countries)
dim(mpd)

# Check column names

names(wdi)
names(countries)
names(mpd)

# View first few rows

head(wdi)
head(countries)
head(mpd)

# Check our six assigned countries

my_countries <- c(
  "DEU",  # Germany
  "CRI",  # Costa Rica
  "LKA",  # Sri Lanka
  "GTM",  # Guatemala
  "TCD",  # Chad
  "PAK"   # Pakistan
)

print(my_countries)

# STEP 3: Inspect dataset columns

# WDI dataset
names(wdi)

# Countries dataset
names(countries)

# Maddison Project Database
names(mpd)

# Check data structure

glimpse(wdi)

glimpse(countries)

glimpse(mpd)

# Check assigned countries in WDI

wdi %>%
  filter(iso3 %in% my_countries) %>%
  distinct(iso3)

# Check assigned countries in Maddison data

mpd %>%
  filter(countrycode %in% my_countries) %>%
  distinct(countrycode)

# QUESTION 1: DATA PREPARATION

# Select required indicators

indicators <- c(
  "gdppc_ppp",
  "life_exp",
  "u5mr",
  "ter_gross",
  "internet",
  "lfp_female",
  "fertility",
  "urban"
)

# Keep observations from 2019 to 2024

wdi_recent <- wdi %>%
  filter(year >= 2019, year <= 2024) %>%
  select(iso3, country, year, all_of(indicators))

# Convert indicators into long format
wdi_long <- wdi_recent %>%
  pivot_longer(
    cols = all_of(indicators),
    names_to = "indicator",
    values_to = "value"
  )

# Select latest available observation
latest_data <- wdi_long %>%
  filter(!is.na(value)) %>%
  group_by(iso3, indicator) %>%
  arrange(desc(year)) %>%
  slice(1) %>%
  ungroup()

# Convert back into wide format
wdi_latest <- latest_data %>%
  select(iso3, country, indicator, value) %>%
  pivot_wider(
    names_from = indicator,
    values_from = value
  )

# Keep countries with all eight indicators
wdi_complete <- wdi_latest %>%
  drop_na(all_of(indicators))

# Check number of countries
nrow(wdi_complete)

# Check assigned countries

my_data <- wdi_complete %>%
  filter(iso3 %in% my_countries)

print(my_data)

# QUESTION 1: CALCULATE SIX INDICATOR SCORES

wdi_scored <- wdi_complete %>%
  mutate(
    
    # 1. GDP per capita (logarithmic score)
    score_gdp = pmin(pmax(
      (log(gdppc_ppp) - log(100)) /
        (log(75000) - log(100)), 0), 1),
    
    # 2. Life expectancy
    score_life = pmin(pmax(
      (life_exp - 20) / (85 - 20), 0), 1),
    
    # 3. Under-5 mortality (reversed)
    score_u5mr = pmin(pmax(
      (200 - u5mr) / 200, 0), 1),
    
    # 4. Tertiary enrollment
    score_ter = pmin(pmax(
      ter_gross / 100, 0), 1),
    
    # 5. Internet use
    score_internet = pmin(pmax(
      internet / 100, 0), 1),
    
    # 6. Female labor force participation
    score_lfp = pmin(pmax(
      lfp_female / 100, 0), 1)
  )

# Check the calculated scores
head(wdi_scored)

# CALCULATE THREE DEVELOPMENT INDICES

wdi_scored <- wdi_scored %>%
  rowwise() %>%
  mutate(
    
    # I1: Arithmetic mean of first five scores
    I1 = mean(c(
      score_gdp,
      score_life,
      score_u5mr,
      score_ter,
      score_internet
    )),
    
    # I2: Geometric mean of first five scores
    I2 = prod(c(
      score_gdp,
      score_life,
      score_u5mr,
      score_ter,
      score_internet
    ))^(1/5),
    
    # I3: Arithmetic mean of all six scores
    I3 = mean(c(
      score_gdp,
      score_life,
      score_u5mr,
      score_ter,
      score_internet,
      score_lfp
    ))
  ) %>%
  ungroup()

# View the three indices
wdi_scored %>%
  select(country, iso3, I1, I2, I3) %>%
  head(10)

# RANK ALL 137 COUNTRIES

wdi_scored <- wdi_scored %>%
  mutate(
    rank_I1 = min_rank(desc(I1)),
    rank_I2 = min_rank(desc(I2)),
    rank_I3 = min_rank(desc(I3))
  )

# Check number of countries
nrow(wdi_scored)

# Display top 10 countries under I1
wdi_scored %>%
  arrange(rank_I1) %>%
  select(country, I1, I2, I3,
         rank_I1, rank_I2, rank_I3) %>%
  head(10)

# GERMANY'S WORLD RANKINGS

germany_ranks <- wdi_scored %>%
  filter(iso3 == "DEU") %>%
  select(country, I1, rank_I1,
         I2, rank_I2,
         I3, rank_I3)

print(germany_ranks)

# QUESTION 1: FIGURE 1 - SLOPEGRAPH

# Select the six assigned countries
my_ranks <- wdi_scored %>%
  filter(iso3 %in% my_countries) %>%
  select(country, rank_I1, rank_I2, rank_I3)

# Convert data into long format
rank_long <- my_ranks %>%
  pivot_longer(
    cols = starts_with("rank_"),
    names_to = "index",
    values_to = "rank"
  ) %>%
  mutate(
    index = factor(
      index,
      levels = c("rank_I1", "rank_I2", "rank_I3"),
      labels = c("I1", "I2", "I3")
    ),
    x = as.numeric(index)
  )

# Display ranking data
print(my_ranks)

# Create Figure 1

figure1 <- ggplot(
  rank_long,
  aes(x = x, y = rank, group = country, color = country)
) +
  
  geom_line(linewidth = 1.1) +
  
  geom_point(size = 3) +
  
  # Label each country at the right end
  geom_text_repel(
    data = rank_long %>% filter(index == "I3"),
    aes(x = 3.05, label = country),
    direction = "y",
    hjust = 0,
    nudge_x = 0.15,
    segment.color = NA,
    size = 3.5,
    show.legend = FALSE
  ) +
  
  scale_x_continuous(
    breaks = 1:3,
    labels = c("I1", "I2", "I3"),
    limits = c(1, 4)
  ) +
  
  scale_y_reverse() +
  
  labs(
    title = "World Rankings of Six Selected Countries",
    subtitle = "Comparison of Three Development Indices",
    x = "Development Index",
    y = "World Rank",
    color = "Country",
    caption = "Source: World Development Indicators"
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom"
  )

# Display the graph
print(figure1)

# Save Figure 1

ggsave(
  "figures/Figure1_Slopegraph.svg",
  plot = figure1,
  width = 11,
  height = 7,
  device = "svg"
)
# Display rankings of all six assigned countries

my_ranks %>%
  arrange(rank_I1) %>%
  print(n = Inf)
# Compare ranking changes

my_ranks %>%
  mutate(
    change_formula = abs(rank_I2 - rank_I1),
    change_indicators = abs(rank_I3 - rank_I1)
  )

# Correlation between six development indicators

score_data <- wdi_scored %>%
  select(
    score_gdp,
    score_life,
    score_u5mr,
    score_ter,
    score_internet,
    score_lfp
  )

correlation_matrix <- cor(score_data)

round(correlation_matrix, 2)



# QUESTION 2: CORRELATION HEATMAP

# Convert correlation matrix into long format

cor_long <- as.data.frame(correlation_matrix) %>%
  rownames_to_column("indicator1") %>%
  pivot_longer(
    cols = -indicator1,
    names_to = "indicator2",
    values_to = "correlation"
  )

# Create heatmap

figure2 <- ggplot(
  cor_long,
  aes(x = indicator1, y = indicator2, fill = correlation)
) +
  
  geom_tile(color = "white", linewidth = 0.5) +
  
  geom_text(
    aes(label = round(correlation, 2)),
    size = 3.5
  ) +
  
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "red",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  
  labs(
    title = "Correlation Between Six Development Indicators",
    subtitle = "World Development Indicators – 137 Countries",
    x = NULL,
    y = NULL,
    fill = "Correlation",
    caption = "Source: World Development Indicators"
  ) +
  
  theme_minimal(base_size = 11) +
  
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

# Display heatmap

print(figure2)



# Save Figure 2

ggsave(
  "figures/Figure2_Correlation_Heatmap.svg",
  plot = figure2,
  width = 10,
  height = 8,
  device = "svg"
)

# Verify file

file.exists("figures/Figure2_Correlation_Heatmap.svg")


# QUESTION 2 - FIGURE 2a
# Spearman Correlation Heatmap of Eight Indicators

# Prepare all eight indicators
cor_data <- wdi_complete %>%
  mutate(log_gdppc = log(gdppc_ppp)) %>%
  select(
    log_gdppc,
    life_exp,
    u5mr,
    ter_gross,
    internet,
    lfp_female,
    fertility,
    urban
  )

# Calculate Spearman correlations
cor_matrix <- cor(
  cor_data,
  method = "spearman",
  use = "complete.obs"
)

# Reorder indicators using hierarchical clustering
hc <- hclust(as.dist(1 - cor_matrix))

ordered_names <- colnames(cor_matrix)[hc$order]

cor_matrix <- cor_matrix[
  ordered_names,
  ordered_names
]

# Convert matrix into long format
cor_long <- as.data.frame(cor_matrix) %>%
  rownames_to_column("indicator1") %>%
  pivot_longer(
    cols = -indicator1,
    names_to = "indicator2",
    values_to = "correlation"
  )

# Create heatmap
figure2a <- ggplot(
  cor_long,
  aes(x = indicator2, y = indicator1, fill = correlation)
) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = round(correlation, 2)),
    size = 3
  ) +
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "red",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  labs(
    title = "Spearman Correlation Between Eight Indicators",
    subtitle = "137 Countries – World Development Indicators",
    x = NULL,
    y = NULL,
    fill = "Correlation",
    caption = "Source: World Development Indicators"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

# Display heatmap
print(figure2a)


ggsave(
  "figures/Figure2a_Spearman_Heatmap.svg",
  plot = figure2a,
  width = 11,
  height = 9,
  device = "svg"
)

file.exists("figures/Figure2a_Spearman_Heatmap.svg")



# QUESTION 2 - FIGURE 2b
# Development Profiles of Six Selected Countries

# Select six countries and their six goalpost scores

profile_data <- wdi_scored %>%
  filter(iso3 %in% my_countries) %>%
  select(
    iso3,
    country,
    score_gdp,
    score_life,
    score_u5mr,
    score_ter,
    score_internet,
    score_lfp
  ) %>%
  pivot_longer(
    cols = starts_with("score_"),
    names_to = "indicator",
    values_to = "score"
  )

# Give indicators readable names

profile_data <- profile_data %>%
  mutate(
    indicator = recode(
      indicator,
      score_gdp = "GDP per capita",
      score_life = "Life expectancy",
      score_u5mr = "Under-5 survival",
      score_ter = "Tertiary enrollment",
      score_internet = "Internet use",
      score_lfp = "Female labour participation"
    )
  )

# Set country order

profile_data$country <- factor(
  profile_data$country,
  levels = c(
    "Germany",
    "Costa Rica",
    "Sri Lanka",
    "Guatemala",
    "Chad",
    "Pakistan"
  )
)

# Create small multiples

figure2b <- ggplot(
  profile_data,
  aes(x = indicator, y = score, fill = indicator)
) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~country, ncol = 2) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2)
  ) +
  labs(
    title = "Development Profiles of Six Selected Countries",
    subtitle = "Comparison of Six Goalpost Scores",
    x = NULL,
    y = "Goalpost Score (0–1)",
    caption = "Source: World Development Indicators"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(
      angle = 35,
      hjust = 1
    ),
    strip.text = element_text(face = "bold")
  )

# Display graph

print(figure2b)



# Save Figure 2b

ggsave(
  "figures/Figure2b_Country_Profiles.svg",
  plot = figure2b,
  width = 12,
  height = 9,
  device = "svg"
)

# Verify saved file

file.exists("figures/Figure2b_Country_Profiles.svg")


# Question 3: Germany GDP per capita (1950–2022)

germany <- mpd %>%
  filter(countrycode == "DEU",
         year >= 1950,
         year <= 2022) %>%
  arrange(year)

# Display Germany's data
print(germany)

# Check the first and last observations
head(germany)
tail(germany)

# Check missing values
sum(is.na(germany$gdppc))


# Calculate annual GDP per capita growth

germany <- germany %>%
  mutate(
    annual_growth = (gdppc / lag(gdppc) - 1) * 100
  )

# Calculate average annual growth rate
average_growth <- mean(germany$annual_growth, na.rm = TRUE)

# Display result
print(round(average_growth, 2))

# Question 3a: GDP per capita (Linear Scale)

p3a <- ggplot(germany, aes(x = year, y = gdppc)) +
  geom_line(color = "blue", linewidth = 0.8) +
  labs(
    title = "Germany GDP per Capita (1950–2022)",
    x = "Year",
    y = "GDP per Capita"
  ) +
  theme_minimal()

print(p3a)

# Save graph
ggsave(
  "figures/Figure3a_Germany_Linear.svg",
  plot = p3a,
  width = 9,
  height = 5
)


# Question 3b: GDP per capita (Logarithmic Scale)

p3b <- ggplot(germany, aes(x = year, y = gdppc)) +
  geom_line(color = "red", linewidth = 0.8) +
  scale_y_log10() +
  labs(
    title = "Germany GDP per Capita (Log Scale), 1950–2022",
    x = "Year",
    y = "GDP per Capita (Log Scale)"
  ) +
  theme_minimal()

print(p3b)

# Save graph
ggsave(
  "figures/Figure3b_Germany_Log.svg",
  plot = p3b,
  width = 9,
  height = 5
)

# Question 3c: GDP per capita Index (1950 = 100)

base_gdp <- germany$gdppc[germany$year == 1950]

germany <- germany %>%
  mutate(gdp_index = (gdppc / base_gdp) * 100)

p3c <- ggplot(germany, aes(x = year, y = gdp_index)) +
  geom_line(color = "darkgreen", linewidth = 0.8) +
  labs(
    title = "Germany GDP per Capita Index (1950 = 100)",
    x = "Year",
    y = "GDP per Capita Index"
  ) +
  theme_minimal()

print(p3c)

# Save graph
ggsave(
  "figures/Figure3c_Germany_Index.svg",
  plot = p3c,
  width = 9,
  height = 5
)

# Question 3d: Log GDP per capita, Moving Average and HP Trend

# Calculate log GDP per capita
germany$log_gdp <- log(germany$gdppc)

# Calculate centered 5-year moving average
germany$moving_avg <- (
  dplyr::lag(germany$log_gdp, 2) +
    dplyr::lag(germany$log_gdp, 1) +
    germany$log_gdp +
    dplyr::lead(germany$log_gdp, 1) +
    dplyr::lead(germany$log_gdp, 2)
) / 5

# Calculate HP trend (lambda = 100)
hp_result <- hpfilter(germany$log_gdp, freq = 100, type = "lambda")

germany$hp_trend <- as.numeric(hp_result$trend)

# Create graph
p3d <- ggplot(germany, aes(x = year)) +
  geom_line(aes(y = log_gdp, color = "Actual Log GDP")) +
  geom_line(aes(y = moving_avg, color = "5-Year Moving Average"),
            linewidth = 0.9, na.rm = TRUE) +
  geom_line(aes(y = hp_trend, color = "HP Trend"),
            linewidth = 1) +
  labs(
    title = "Germany Log GDP per Capita with Moving Average and HP Trend",
    x = "Year",
    y = "Log GDP per Capita",
    color = "Series"
  ) +
  theme_minimal()

print(p3d)

# Save graph
ggsave(
  "figures/Figure3d_Germany_HP_Trend.svg",
  plot = p3d,
  width = 9,
  height = 5
)

# ==========================================
# QUESTION 4: WORLD GDP TRAJECTORIES
# ==========================================

# Read Maddison Project Database directly from GitHub

mpd_q4_raw <- read.csv(
  "https://raw.githubusercontent.com/rafi-amiruddin/DVTE/main/data/mpd2023.csv"
)

# Check column names
names(mpd_q4_raw)

# View first six rows
head(mpd_q4_raw)

# Question 4: Prepare balanced panel

# Keep years 1950 to 2022 and remove excluded countries
panel_data <- subset(
  mpd_q4_raw,
  year >= 1950 & year <= 2022 &
    !countrycode %in% c("RUS", "SUN", "CSK", "YUG") &
    !is.na(gdppc)
)

# Count unique years available for each country
year_counts <- tapply(
  panel_data$year,
  panel_data$countrycode,
  function(x) length(unique(x))
)

# Keep countries with all 73 years
valid_countries <- names(year_counts[year_counts == 73])

# Create final balanced dataset
panel141 <- panel_data[
  panel_data$countrycode %in% valid_countries,
]

# Check results
length(unique(panel141$countrycode))
length(unique(panel141$year))
nrow(panel141)

# QUESTION 4 - FIGURE 4a
# GDP per capita trajectories of 141 countries

library(ggplot2)

# Assigned countries
my_countries <- c("DEU", "CRI", "LKA", "GTM", "TCD", "PAK")

# Create graph
figure4a <- ggplot(panel141,
                   aes(x = year, y = gdppc,
                       group = countrycode)) +
  
  # Background trajectories of all countries
  geom_line(color = "grey75", alpha = 0.5) +
  
  # Highlight assigned countries
  geom_line(
    data = subset(panel141, countrycode %in% my_countries),
    aes(color = country),
    linewidth = 1
  ) +
  
  labs(
    title = "GDP per Capita Trajectories: 141 Countries",
    subtitle = "1950–2022 | Assigned countries highlighted",
    x = "Year",
    y = "GDP per capita",
    color = "Assigned Countries"
  ) +
  
  theme_minimal()

# Display graph
print(figure4a)

# Save graph
ggsave(
  "figures/Figure4a_World_Trajectories.svg",
  plot = figure4a,
  width = 12,
  height = 7
)

# QUESTION 4 - FIGURE 4b
# Event-time graph around GDP per capita doubling year

# Assigned countries
my_countries <- c("DEU", "CRI", "LKA", "GTM", "TCD", "PAK")

# Extract assigned countries
event_data <- subset(
  panel141,
  countrycode %in% my_countries
)

# Find each country's first year and GDP per capita doubling year
doubling_info <- do.call(
  rbind,
  lapply(my_countries, function(code) {
    
    country_data <- subset(
      event_data,
      countrycode == code
    )
    
    country_data <- country_data[order(country_data$year), ]
    
    base_gdp <- country_data$gdppc[1]
    
    doubling_year <- min(
      country_data$year[country_data$gdppc >= 2 * base_gdp],
      na.rm = TRUE
    )
    
    data.frame(
      countrycode = code,
      country = country_data$country[1],
      doubling_year = doubling_year
    )
  })
)

# Display doubling years
print(doubling_info)

# Create event time variable
event_data$event_time <- NA

for (i in 1:nrow(doubling_info)) {
  
  code <- doubling_info$countrycode[i]
  double_year <- doubling_info$doubling_year[i]
  
  event_data$event_time[
    event_data$countrycode == code
  ] <- event_data$year[
    event_data$countrycode == code
  ] - double_year
}

# Keep 20 years before and after doubling
event_data <- subset(
  event_data,
  event_time >= -20 & event_time <= 20
)

# Calculate average GDP per capita relative to doubling year
event_data$relative_gdp <- NA

for (code in my_countries) {
  
  base <- subset(
    panel141,
    countrycode == code &
      year == doubling_info$doubling_year[
        doubling_info$countrycode == code
      ]
  )$gdppc
  
  event_data$relative_gdp[
    event_data$countrycode == code
  ] <- event_data$gdppc[
    event_data$countrycode == code
  ] / base * 100
}

# Create graph
figure4b <- ggplot(
  event_data,
  aes(
    x = event_time,
    y = relative_gdp,
    color = country
  )
) +
  geom_line(linewidth = 1) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed"
  ) +
  labs(
    title = "GDP per Capita Around the Doubling Year",
    subtitle = "Event time: 20 years before and after doubling",
    x = "Years from Doubling Year",
    y = "GDP per Capita (Doubling Year = 100)",
    color = "Country"
  ) +
  theme_minimal()

# Display graph
print(figure4b)

# Save graph
ggsave(
  "figures/Figure4b_Event_Time.svg",
  plot = figure4b,
  width = 12,
  height = 7
)

# QUESTION 4 - FIGURE 4c
# Sigma Convergence

# Calculate log GDP per capita
panel141$log_gdppc <- log(panel141$gdppc)

# Calculate standard deviation for six assigned countries
six_country_data <- subset(
  panel141,
  countrycode %in% my_countries
)

six_sd <- aggregate(
  log_gdppc ~ year,
  data = six_country_data,
  FUN = sd
)

names(six_sd)[2] <- "Six_Countries"

# Calculate standard deviation for all 141 countries
all_sd <- aggregate(
  log_gdppc ~ year,
  data = panel141,
  FUN = sd
)

names(all_sd)[2] <- "All_141_Countries"

# Combine both results
sigma_data <- merge(
  six_sd,
  all_sd,
  by = "year"
)

# Display 1950 and 2022 values
print(sigma_data[
  sigma_data$year %in% c(1950, 2022),
])

# Reshape data for graph
sigma_long <- rbind(
  data.frame(
    year = sigma_data$year,
    group = "Six Assigned Countries",
    sd = sigma_data$Six_Countries
  ),
  data.frame(
    year = sigma_data$year,
    group = "All 141 Countries",
    sd = sigma_data$All_141_Countries
  )
)

# Create graph
figure4c <- ggplot(
  sigma_long,
  aes(x = year, y = sd, color = group)
) +
  geom_line(linewidth = 1) +
  labs(
    title = "Sigma Convergence: GDP per Capita",
    subtitle = "Six Assigned Countries vs All 141 Countries",
    x = "Year",
    y = "Standard Deviation of Log GDP per Capita",
    color = "Country Group"
  ) +
  theme_minimal()

# Display graph
print(figure4c)

# Save graph
ggsave(
  "figures/Figure4c_Sigma_Convergence.svg",
  plot = figure4c,
  width = 12,
  height = 7
)
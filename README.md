# ECO346-A2-FA24-BED-086
ECO346 Assignment 2 - Data Visualization Techniques for Economists
# ECO346 Assignment 2

**Student Registration:** FA24-BED-086  
**Assigned Group:** Balochistan – Rural

## Project Description
This project analyzes development indicators using data from the World Development Indicators (WDI).

## Countries Selected
- Germany
- Costa Rica
- Sri Lanka
- Guatemala
- Pakistan
- Chad

## Analysis
The project includes:
- Development index rankings.
- Comparison of development indicators.
- Pearson correlation analysis.
- Spearman correlation analysis.
- Country development profiles.

## Tools Used
- R Programming Language
- RStudio
- Git and GitHub

## Project Structure
- `code/` – R scripts.
- `figures/` – Saved graphs and visualizations.
- `README.md` – Project information.



## Question 1: Development Index Rankings

The results show that changing the indicators from I1 to I3 affected country rankings more than changing the index formula from I1 to I2. The rankings under I1 and I2 remained almost the same because the first five development indicators were strongly correlated. However, adding female labour-force participation in I3 caused greater changes because this indicator was weakly correlated with the other indicators. For example, Pakistan's rank changed from 116 under I1 to 128 under I3, while Germany improved from 24 to 22. This suggests that the selection of indicators has a greater influence on the development index than the choice between arithmetic and geometric means. However, a single index cannot capture every aspect of development.

## Question 2: Correlation and Country Profiles

The heatmap shows that female labour-force participation is the least-correlated indicator among the development indicators. This means it provides a different dimension of development and can influence country rankings when included in the index. Chad's profile differs from the general pattern shown in the heatmap, as its scores show a different development pattern compared with the other five countries. I chose small multiples to present the six countries in separate panels. This visualization makes it easier to examine and compare the indicators within each country. However, comparing all six countries simultaneously is more difficult because the reader must move between different panels. Overall, the heatmap and country profiles show that development indicators do not always move together.

## Question 3: Germany's GDP per Capita Growth (1950–2022)

Figure 3 presents Germany's GDP per capita growth from 1950 to 2022. Figure 3a shows GDP per capita on a linear scale, while Figure 3b uses a logarithmic scale. The logarithmic scale provides a clearer picture of proportional growth over time, whereas the linear scale emphasizes absolute changes. Figure 3c uses 1950 as the base year, assigning an index value of 100. Choosing another base year would change the index values but would not change the overall growth pattern. Figure 3d compares the centered five-year moving average with the Hodrick–Prescott (HP) trend. The moving average captures short-term fluctuations, while the HP filter shows the long-term trend. During 2018–2022, both lines move upward and remain very close together, indicating a similar growth pattern. Germany's average annual GDP per capita growth rate from 1950 to 2022 was **2.88%**.

## Question 4: International GDP per Capita Trends

Figure 4a shows GDP per capita growth for 141 countries from 1950 to 2022, highlighting the six assigned countries. The results show considerable differences in economic growth across countries. Figure 4b compares countries' GDP per capita around their first doubling year. Germany achieved its first doubling in 1961, followed by Costa Rica in 1972, Pakistan in 1983, Sri Lanka in 1991, Chad in 2010 and Guatemala in 2011. This event-time graph makes it easier to compare economic growth before and after doubling, which is difficult to observe in Figure 4a because countries reached this point in different years. Figure 4c shows that the standard deviation for our six countries increased from 0.77 in 1950 to 1.16 in 2022. For all 141 countries, it also increased from 0.94 to 1.27. This indicates sigma divergence rather than convergence. However, our conclusion is limited because the assigned group contains only six countries and may not represent all countries.
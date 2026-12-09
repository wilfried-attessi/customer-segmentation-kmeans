# Credit Card Customer Segmentation (K-means, R)

Behavioural segmentation of survey respondents based on how they use credit cards: how many cards they hold, how much balance they carry, how often they pay it off, and how varied their payment habits are.

## Approach
1. **Cleaning** – removed the survey question row, standardised text answers, converted multi-select questions into 0/1 indicators.
2. **Feature engineering** – turned ordinal survey answers into numeric features:
   - `cards_owned` (1–6)
   - `monthly_balance_mid` (midpoint of the balance range, USD)
   - `payoff_score` (1 = never pays off, 5 = always)
   - `cc_share_pct` (share of purchases made by credit card, midpoint %)
   - `usage_change` (−2 to +2 over the last two months)
   - `payment_method_variety` and `cc_purchase_type_variety` (count of selected options)
3. **Clustering** – standardised the features, chose k = 3 with the elbow and silhouette methods, ran k-means with 25 random starts.
4. **Profiling** – segment size, index vs overall mean (100 = average), top 3 differentiators per segment, and one-way ANOVA to confirm the segments differ.
5. **Visualisation** – segment size, standardised behaviour profile, PCA projection.

Demographics were deliberately kept out of the clustering and used only to describe the segments.

## Tools
R · tidyverse · cluster · factoextra

## Run it
```r
# install.packages(c("tidyverse", "readxl", "cluster", "factoextra"))
# put Purchasing_data.xlsx in data/
source("segmentation.R")
```
Outputs are written to `output/`.

## Files
- [`segmentation.R`](segmentation.R) – full pipeline, from raw survey to segment profiles

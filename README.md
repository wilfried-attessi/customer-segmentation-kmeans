# Credit Card Customer Segmentation (K-means, R)

Behavioural segmentation of survey respondents based on how they use credit cards: how many cards they hold, how much balance they carry, how often they pay it off, and how varied their payment habits are.

## What the groups tell us

Of 4,362 survey responses, **2,094** had complete values for the seven features. With k = 3, the groups contain 908, 331 and 855 respondents. The smallest group has the highest average balance midpoint. The third group uses credit cards for the largest share of purchases.

The average silhouette is **0.188**. The clusters overlap, and dropping incomplete responses could bias the profiles. I use them for exploration. ANOVA on variables that built the groups cannot independently validate them. A useful next check would measure stability across resampled respondents.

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
4. **Profiling** – segment size, index vs overall mean (100 = average), top 3 differentiators per segment, and descriptive ANOVA on the features used to construct the segments.
5. **Visualisation** – segment size, standardised behaviour profile, PCA projection.

Demographics and respondent IDs stay out of the clustering inputs.

## Tools
R · tidyverse · cluster · factoextra

## Run it

Install `tidyverse`, `readxl`, `cluster` and `factoextra` in R. Then run the test with generated survey answers.

```sh
Rscript test_segments.R
```

The test checks row alignment, removal of incomplete inputs, the exclusion of IDs and the summary exports. It requires no workbook.

To use the original format, set `SURVEY_FILE` to the local workbook or use `data/Purchasing_data.xlsx`. The first row after the header contains question text. Run [segmentation.R](segmentation.R) in a fresh session. By default, only summaries and plots are saved in `output/`. Individual assignments remain in memory.

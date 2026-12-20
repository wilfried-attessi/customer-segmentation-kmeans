# Credit Card Customer Segmentation (K-means)
# Behavioural segmentation of survey respondents based on credit card usage.
#
# Data: place Purchasing_data.xlsx in data/ (not included in this repository).

library(tidyverse)
library(readxl)
library(cluster)
library(factoextra)
library(stringr)

set.seed(123)  # reproducible clusters

# ------------------------------------------------------------
# 1. Load and explore
# ------------------------------------------------------------
if (exists("survey_fixture", inherits=FALSE)) {
  raw <- survey_fixture
} else {
  raw <- read_excel(Sys.getenv("SURVEY_FILE", "data/Purchasing_data.xlsx"))
}

stopifnot(nrow(raw) > 1)

# Row 1 holds the survey question text, not a response
clean <- raw[-1, ]
dim(raw); dim(clean)

# ------------------------------------------------------------
# 2. Segmentation variables (behavioural, not demographic)
# ------------------------------------------------------------
# Demographics are kept for profiling only, not for clustering.
q01_cols <- paste0("Q01_", 1:15)  # payment methods (multi-select)
q07_cols <- paste0("Q07_", 1:6)   # credit card purchase types (multi-select)

# Multi-select answers -> 1 (selected) / 0 (not selected)
to_binary_multiselect <- function(x) {
  x <- str_squish(as.character(x))
  case_when(
    is.na(x) ~ NA_real_,
    x %in% c("0", "0.0", "") ~ 0,
    str_detect(x, regex("in the past 12 months|select all that apply|which of the following",
                        ignore_case = TRUE)) ~ 0,
    TRUE ~ 1
  )
}

# ------------------------------------------------------------
# 3. Feature engineering
# ------------------------------------------------------------
# Q02 -> cards_owned          Q03 -> monthly_balance_mid (midpoint, USD)
# Q04 -> payoff_score (1-5)   Q05 -> cc_share_pct (midpoint %)
# Q06 -> usage_change (-2..2) Q01/Q07 -> variety indices
work <- clean %>%
  mutate(across(all_of(q01_cols), to_binary_multiselect)) %>%
  mutate(across(all_of(q07_cols), to_binary_multiselect)) %>%
  mutate(
    Q02 = str_squish(as.character(Q02)),
    cards_owned = case_when(
      Q02 == "One" ~ 1, Q02 == "Two" ~ 2, Q02 == "Three" ~ 3,
      Q02 == "Four" ~ 4, Q02 == "Five" ~ 5, Q02 == "More than five" ~ 6,
      TRUE ~ NA_real_
    ),

    Q03 = str_squish(as.character(Q03)),
    monthly_balance_mid = case_when(
      Q03 == "Zero" ~ 0,
      Q03 == "Less than $500" ~ 250,
      Q03 == "$501 to $1,000" ~ 750,
      Q03 == "$1,001 to $2,000" ~ 1500,
      Q03 == "$2,001 to $3,000" ~ 2500,
      Q03 == "$3,001 to $4,000" ~ 3500,
      Q03 == "$4,001 to $5,000" ~ 4500,
      Q03 == "$5,001 to $7,000" ~ 6000,
      Q03 == "$7,001 to $10,000" ~ 8500,
      Q03 == "More than $10,000" ~ 11000,
      TRUE ~ NA_real_
    ),

    Q04 = str_squish(as.character(Q04)),
    payoff_score = case_when(
      Q04 == "Never" ~ 1, Q04 == "Rarely" ~ 2, Q04 == "Sometimes" ~ 3,
      Q04 == "Usually" ~ 4, Q04 == "Always" ~ 5,
      TRUE ~ NA_real_
    ),

    Q05 = str_squish(as.character(Q05)),
    cc_share_pct = case_when(
      Q05 == "Never used credit card" ~ 0,
      str_detect(Q05, regex("Less than 20 percent", ignore_case = TRUE)) ~ 10,
      str_detect(Q05, regex("at least 20 percent but less than 40 percent", ignore_case = TRUE)) ~ 30,
      str_detect(Q05, regex("at least 40 percent but less than 60 percent", ignore_case = TRUE)) ~ 50,
      str_detect(Q05, regex("at least 60 percent but less than 80 percent", ignore_case = TRUE)) ~ 70,
      str_detect(Q05, regex("At least 80 percent", ignore_case = TRUE)) ~ 90,
      TRUE ~ NA_real_
    ),

    Q06 = str_squish(as.character(Q06)),
    usage_change = case_when(
      Q06 == "Decreased significantly" ~ -2,
      Q06 == "Decreased somewhat" ~ -1,
      Q06 == "Stayed about the same" ~ 0,
      Q06 == "Increased somewhat" ~ 1,
      Q06 == "Increased significantly" ~ 2,
      TRUE ~ NA_real_
    ),

    payment_method_variety   = rowSums(across(all_of(q01_cols)), na.rm = TRUE),
    cc_purchase_type_variety = rowSums(across(all_of(q07_cols)), na.rm = TRUE),

    resp_id = row_number()
  )

# ------------------------------------------------------------
# 4. Segmentation table (complete cases)
# ------------------------------------------------------------
seg_vars <- c("cards_owned", "monthly_balance_mid", "payoff_score",
              "cc_share_pct", "usage_change",
              "payment_method_variety", "cc_purchase_type_variety")

work_cc <- work %>%
  select(resp_id, all_of(seg_vars)) %>%
  drop_na()

dim(work); dim(work_cc)

# ------------------------------------------------------------
# 5. Scale and choose k
# ------------------------------------------------------------
scaled <- work_cc %>%
  select(-resp_id) %>%   # IDs never go into k-means
  scale()

elbow_plot <- fviz_nbclust(scaled, kmeans, method = "wss") +
  labs(title = "Elbow method (WSS)")

silhouette_plot <- fviz_nbclust(scaled, kmeans, method = "silhouette") +
  labs(title = "Silhouette method")

# ------------------------------------------------------------
# 6. K-means
# ------------------------------------------------------------
k <- 3  # chosen from elbow + silhouette

set.seed(123)
kmeans_result <- kmeans(scaled, centers = k, nstart = 25)

work_clustered <- work_cc %>%
  mutate(cluster = factor(kmeans_result$cluster))

table(work_clustered$cluster)

# Cluster quality
sil <- silhouette(kmeans_result$cluster, dist(scaled))
silhouette_score <- mean(sil[, 3])
print(silhouette_score)

# ------------------------------------------------------------
# 7. Profiling
# ------------------------------------------------------------
cluster_summary <- work_clustered %>%
  group_by(cluster) %>%
  summarise(
    n = n(),
    across(all_of(seg_vars), mean, .names = "avg_{.col}"),
    .groups = "drop"
  )
cluster_summary

# Attach clusters back to the full dataset
final_data <- work %>%
  left_join(work_clustered %>% select(resp_id, cluster), by = "resp_id")

stopifnot(sum(!is.na(final_data$cluster)) == nrow(work_cc))

# Index vs overall mean (100 = average)
overall_means <- work_clustered %>% summarise(across(all_of(seg_vars), mean))

segment_index <- work_clustered %>%
  group_by(cluster) %>%
  summarise(across(all_of(seg_vars), mean), .groups = "drop") %>%
  mutate(across(all_of(seg_vars), ~ if (abs(overall_means[[cur_column()]]) < 1e-8 || cur_column() == "usage_change") NA_real_ else .x / overall_means[[cur_column()]] * 100))
segment_index

# Top 3 differentiators per segment
top_traits <- segment_index %>%
  pivot_longer(all_of(seg_vars), names_to = "feature", values_to = "index") %>%
  group_by(cluster) %>%
  filter(is.finite(index)) %>%
  slice_max(index, n = 3, with_ties = FALSE) %>%
  ungroup()
top_traits

# Segment size
segment_size <- work_clustered %>%
  count(cluster) %>%
  mutate(share_pct = round(n / sum(n) * 100, 1))
segment_size

# Descriptive only. These features were used to construct the groups.
anova_results <- map_dfr(seg_vars, function(v) {
  fit <- aov(as.formula(paste(v, "~ cluster")), data = work_clustered)
  tibble(feature = v, p_value = summary(fit)[[1]][["Pr(>F)"]][1])
}) %>% arrange(p_value)
anova_results

# ------------------------------------------------------------
# 8. Visualisation
# ------------------------------------------------------------
size_plot <- ggplot(segment_size, aes(cluster, share_pct)) +
  geom_col() +
  geom_text(aes(label = paste0(share_pct, "%")), vjust = -0.4) +
  labs(title = "Segment size (share of respondents)", x = "Cluster", y = "Share (%)") +
  theme_minimal()

profile_long <- work_clustered %>%
  pivot_longer(all_of(seg_vars), names_to = "feature", values_to = "value") %>%
  group_by(feature) %>%
  mutate(z = (value - mean(value)) / sd(value)) %>%
  group_by(cluster, feature) %>%
  summarise(mean_z = mean(z), .groups = "drop")

profile_plot <- ggplot(profile_long, aes(feature, mean_z, fill = cluster)) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(title = "Behaviour profile by segment (standardised means)", x = "", y = "Mean z-score") +
  theme_minimal()

pca <- prcomp(scaled)
data_pca <- as.data.frame(pca$x[, 1:2]) %>% mutate(cluster = work_clustered$cluster)

pca_plot <- ggplot(data_pca, aes(PC1, PC2, color = cluster)) +
  geom_point(alpha = 0.7) +
  labs(title = "K-means clusters (PCA projection)") +
  theme_minimal()

# ------------------------------------------------------------
# 9. Export
# ------------------------------------------------------------
out <- Sys.getenv("SURVEY_OUTPUT", "output")
dir.create(out, showWarnings = FALSE, recursive = TRUE)
write_csv(cluster_summary, file.path(out,"cluster_summary.csv"))
write_csv(segment_size, file.path(out,"segment_size.csv"))
write_csv(profile_long, file.path(out,"feature_profiles.csv"))
write_csv(top_traits, file.path(out,"top_traits.csv"))
plots <- list(elbow=elbow_plot, silhouette=silhouette_plot, size=size_plot,
              profile=profile_plot, pca=pca_plot)
for (name in names(plots)) {
  ggsave(file.path(out,paste0(name,".png")), plot=plots[[name]],
         width=8, height=5, dpi=130, bg="white")
}
# Individual assignments stay in memory by default.
if (identical(Sys.getenv("EXPORT_RESPONDENTS"), "yes")) {
  write_csv(work_clustered, file.path(out,"respondents_clustered.csv"))
  write_csv(final_data, file.path(out,"full_data_with_clusters.csv"))
}
stopifnot(nrow(cluster_summary)==k, sum(cluster_summary$n)==nrow(work_cc),
          !"resp_id" %in% colnames(scaled), is.finite(silhouette_score))

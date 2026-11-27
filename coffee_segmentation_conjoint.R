# =============================================================
# MARKETING ANALYTICS ASSIGNMENT - MSc Level
# Script 01: Exploratory Data Analysis & Data Cleaning
# Name: Harsh Vikram Singh
# Date: May 12th 2026
# =============================================================

# ---- 0. install packages ----
# install.packages("ggrepel")
#install.packages("factoextra")


# ---- 1. Load Libraries ----
library(tidyverse)
library(skimr)       # Extended summary statistics
library(ggplot2)
library(scales)
library(gridExtra)
library(lubridate)
library(scales)
library(cluster)       # silhouette()
library(factoextra)    # fviz_nbclust(), fviz_cluster()
library(RColorBrewer)
library(ggrepel)     # Non-overlapping text labels on plots

# ---- 2. Load Datasets ----
retail     <- read_csv("data/Retail transaction data.csv")
prospect   <- read_csv("data/Prospect customers info.csv")
conjoint   <- read_csv("data/Conjoint survey results-1.csv")
profiles   <- read_csv("data/Product profiles.csv")
attributes <- read_csv("data/Product attributes information.csv")

# Quick structural overview
glimpse(retail)
glimpse(prospect)
glimpse(conjoint)
glimpse(profiles)
glimpse(attributes)


# =============================================================
# 3. RETAIL TRANSACTION DATA - Cleaning
# =============================================================

# 3a. Parse dates
retail <- retail %>%
  mutate(InvoiceDate = as.Date(InvoiceDate))

# 3b. Remove 2 exact duplicate rows
retail <- retail %>%
  distinct()
# Rows after deduplication: 4,998

# 3c. Add TotalSpend column (UnitPrice x Quantity)
retail <- retail %>%
  mutate(TotalSpend = UnitPrice * Quantity)

# 3d. Handle ProductCategory missing values (36 rows, ~0.7%)
# Most missing rows also have UnitPrice > £100 (bulk/non-grocery items).
# I retain them in the full dataset but exclude from category-level analysis.
cat("Missing ProductCategory:", sum(is.na(retail$ProductCategory)), "\n")

# 3e. Flag and inspect UnitPrice outliers (>£100, n=12)
# These appear to be bulk purchases or non-grocery items (e.g., alcohol at £125,
# one extreme £1,592.49 transaction for C0483).
# I keep them in the full dataset but cap them for RFM monetary to avoid skewing.
retail <- retail %>%
  mutate(UnitPrice_flag = ifelse(UnitPrice > 100, "outlier", "normal"))

# 3f. Flag extreme Quantity (>500, n=2)
# One coffee transaction: CustomerID C1187, Quantity=1930, UnitPrice=£2.55
# This is a bulk/trade buyer, not a typical household consumer.
retail <- retail %>%
  mutate(Quantity_flag = ifelse(Quantity > 500, "bulk", "normal"))

# 3g. Recode categorical variables for readability
retail <- retail %>%
  mutate(
    Education_label = case_when(
      Education == 1 ~ "No degree",
      Education == 2 ~ "Undergraduate",
      Education == 3 ~ "Postgraduate",
      TRUE ~ NA_character_
    ),
    Married_label = ifelse(Married == 1, "Married", "Not married")
  )

# 3h. Summary check
skim(retail)


# =============================================================
# 4. PROSPECT CUSTOMER DATA - Cleaning
# =============================================================

# No missing values; clean dataset.
# Recode for consistency with retail
prospect <- prospect %>%
  mutate(
    Education_label = case_when(
      Education == 1 ~ "No degree",
      Education == 2 ~ "Undergraduate",
      Education == 3 ~ "Postgraduate",
      TRUE ~ NA_character_
    ),
    Married_label = ifelse(Married == 1, "Married", "Not married")
  )

skim(prospect)


# =============================================================
# 5. CONJOINT SURVEY DATA - Cleaning
# =============================================================

# 5a. Standardise factor levels
conjoint <- conjoint %>%
  mutate(
    format         = factor(format,         levels = c("Instant","Capsule","Ground","Whole bean")),
    strength       = factor(strength,        levels = c("Mild","Medium","Dark")),
    origin         = factor(origin,          levels = c("House blend","100% Arabica blend","Single-origin")),
    sustainability = factor(sustainability,  levels = c("No","Yes")),
    price          = as.integer(price)
  )

# 5b. Verify each respondent rated all 16 products
ratings_per_respondent <- conjoint %>%
  group_by(respondent_id) %>%
  summarise(n_ratings = n())

cat("All respondents rated 16 products:", all(ratings_per_respondent$n_ratings == 16), "\n")
# Result: TRUE - balanced design, no missing ratings

# 5c. Rating distribution check
cat("\nRating distribution:\n")
print(table(conjoint$rating))
# Ratings range 1-7, median = 5. Distribution is left-skewed (most ratings 4-6)

skim(conjoint)


# =============================================================
# 6. PRODUCT ATTRIBUTES - Cleaning
# =============================================================

# Note: column is misspelled "sustaintability_claim" in source file
attributes <- attributes %>%
  rename(sustainability_claim = sustaintability_claim)

# Create brand variable by extracting prefix from product_name
attributes <- attributes %>%
  mutate(brand = str_extract(product_name, "^[A-Za-z]+"))

cat("Brands in dataset:\n")
print(table(attributes$brand))

skim(attributes)


# =============================================================
# 7. EDA VISUALISATIONS
# =============================================================

# ---- 7a. Retail: Spend distribution by product category ----
retail %>%
  filter(!is.na(ProductCategory)) %>%
  group_by(ProductCategory) %>%
  summarise(TotalRevenue = sum(TotalSpend)) %>%
  ggplot(aes(x = reorder(ProductCategory, TotalRevenue), y = TotalRevenue)) +
  geom_col(fill = "#2C5F8A") +
  coord_flip() +
  scale_y_continuous(labels = comma) +
  labs(title = "Total Revenue by Product Category",
       x = NULL, y = "Total Revenue (£)") +
  theme_minimal()

# ---- 7b. Retail: Income distribution ----
ggplot(retail %>% distinct(CustomerID, .keep_all = TRUE),
       aes(x = Income)) +
  geom_histogram(bins = 20, fill = "#2C5F8A", colour = "white") +
  scale_x_continuous(labels = comma) +
  labs(title = "Income Distribution (Existing Customers)",
       x = "Annual Household Income (£k)", y = "Count") +
  theme_minimal()

# ---- 7c. Retail: Age distribution ----
ggplot(retail %>% distinct(CustomerID, .keep_all = TRUE),
       aes(x = Age)) +
  geom_histogram(bins = 20, fill = "#5BA4CF", colour = "white") +
  labs(title = "Age Distribution (Existing Customers)",
       x = "Age", y = "Count") +
  theme_minimal()

# ---- 7d. Conjoint: Average rating by format ----
conjoint %>%
  group_by(format) %>%
  summarise(avg_rating = mean(rating)) %>%
  ggplot(aes(x = reorder(format, avg_rating), y = avg_rating)) +
  geom_col(fill = "#3B7A57") +
  coord_flip() +
  labs(title = "Average Purchase Likelihood by Coffee Format",
       x = "Format", y = "Mean Rating (1-7)") +
  theme_minimal()

# ---- 7e. Conjoint: Average rating by price ----
conjoint %>%
  group_by(price) %>%
  summarise(avg_rating = mean(rating)) %>%
  ggplot(aes(x = price, y = avg_rating)) +
  geom_line(colour = "#C0392B", linewidth = 1.2) +
  geom_point(size = 3, colour = "#C0392B") +
  scale_x_continuous(breaks = 3:6, labels = paste0("£", 3:6)) +
  labs(title = "Price Sensitivity: Average Rating by Price Point",
       x = "Price", y = "Mean Rating (1-7)") +
  theme_minimal()

# ---- 7f. Conjoint: Rating by sustainability claim ----
conjoint %>%
  group_by(sustainability) %>%
  summarise(avg_rating = mean(rating)) %>%
  ggplot(aes(x = sustainability, y = avg_rating, fill = sustainability)) +
  geom_col(show.legend = FALSE) +
  scale_fill_manual(values = c("No" = "#E74C3C", "Yes" = "#27AE60")) +
  labs(title = "Impact of Sustainability Claim on Purchase Likelihood",
       x = "Sustainability Claim", y = "Mean Rating (1-7)") +
  theme_minimal()

# ---- 7g. Product attributes: Perceptual map (taste vs. premium) ----
attributes %>%
  ggplot(aes(x = taste_quality, y = premium, label = brand)) +
  geom_point(aes(colour = brand), size = 3) +
  geom_text(nudge_y = 0.2, size = 3) +
  labs(title = "Perceptual Map: Taste Quality vs. Premium Perception",
       x = "Taste Quality (1-7)", y = "Premium Perception (1-7)") +
  theme_minimal() +
  theme(legend.position = "none")


# =============================================================
# 8. RFM ANALYSIS PREP (from Retail data)
# =============================================================

# Set reference date as one day after last transaction
reference_date <- max(retail$InvoiceDate) + 1

# Build RFM table at customer level
# Exclude bulk outlier customer C1187 (Quantity=1930, distorts Monetary)
rfm <- retail %>%
  filter(CustomerID != "C1187",          # bulk buyer
         UnitPrice_flag != "outlier") %>% # extreme price rows
  group_by(CustomerID) %>%
  summarise(
    Recency   = as.integer(reference_date - max(InvoiceDate)),
    Frequency = n_distinct(InvoiceNo),
    Monetary  = sum(TotalSpend)
  ) %>%
  ungroup()

# Merge with demographic data (one row per customer)
customer_demo <- retail %>%
  distinct(CustomerID, .keep_all = TRUE) %>%
  select(CustomerID, Married, HouseholdSize, Income, Age, ZipCode, Work, Education)

rfm_full <- rfm %>%
  left_join(customer_demo, by = "CustomerID")

# Summary
cat("\nRFM Summary:\n")
print(summary(rfm_full))

# Identify coffee buyers
coffee_buyers <- retail %>%
  filter(ProductCategory == "Coffee") %>%
  pull(CustomerID) %>%
  unique()

rfm_full <- rfm_full %>%
  mutate(coffee_buyer = ifelse(CustomerID %in% coffee_buyers, "Yes", "No"))

cat("\nCoffee buyers vs non-buyers in RFM:\n")
print(table(rfm_full$coffee_buyer))

# ---- 9. Cleaned data ----
# The cleaned objects (retail, rfm_full, conjoint) are already in memory
# from Sections 3-8, so the script runs end to end without intermediate files.

# Confirm dimensions
cat("RFM customers:", nrow(rfm_full), "\n")   # Expect 924
cat("Conjoint rows:", nrow(conjoint), "\n")   # Expect 3200


# =============================================================
# 10. FEATURE PREPARATION FOR CLUSTERING
# =============================================================

# Variables selected for segmentation:
#
# RFM:
#   Recency - Days since last purchase (engagement signal)
#   Frequency - Number of distinct invoices (loyalty signal)
#   Monetary - Total spend (value signal)
#
# Demographics:
#   Income  - Proxy for price sensitivity and tier preference
#   Age  - Shapes format and channel preferences
#   HouseholdSize - Influences pack size and purchase quantity
#   Education - Associated with quality-consciousness and label reading
#
# Variables excluded:
#   ZipCode   - Geographic; not directly actionable for product positioning
#   Work  - Too granular (11 categories); adds noise without clear
#               marketing interpretation at this stage
#   Married - Binary; available for profiling after clustering

# Create feature matrix
X <- rfm_full %>%
  select(Recency, Frequency, Monetary, Income, Age, HouseholdSize, Education)

# Log-transform right-skewed RFM variables to reduce outlier influence
# Both Monetary (max £1,374) and Frequency (max 21) are heavily right-skewed.
X <- X %>%
  mutate(
    Monetary  = log1p(Monetary),
    Frequency = log1p(Frequency)
  )

# Standardise all features to zero mean, unit variance.
# K-means uses Euclidean distance; without scaling, Income (35-175)
# would dominate over Education (1-3).
X_scaled <- scale(X)

cat("\nFeature scaling check (means should be ~0, sd ~1):\n")
print(round(apply(X_scaled, 2, mean), 4))
print(round(apply(X_scaled, 2, sd),  4))


# =============================================================
# 11. OPTIMAL NUMBER OF CLUSTERS
# =============================================================

set.seed(40502638)

# ---- 11a. Elbow Method (Within-Cluster Sum of Squares) ----
# The "elbow" is where adding more clusters yields diminishing inertia returns.
fviz_nbclust(X_scaled, kmeans, method = "wss", k.max = 8,
             linecolor = "#2C5F8A") +
  labs(title = "Elbow Method: Optimal k for K-Means Clustering",
       x = "Number of Clusters (k)", y = "Total Within-Cluster SS") +
  theme_minimal()

# ---- 11b. Silhouette Method ----
fviz_nbclust(X_scaled, kmeans, method = "silhouette", k.max = 8,
             linecolor = "#C0392B") +
  labs(title = "Silhouette Method: Optimal k for K-Means Clustering",
       x = "Number of Clusters (k)", y = "Average Silhouette Width") +
  theme_minimal()

# ---- 11c. Manual silhouette scores for reference ----
sil_scores <- map_dbl(2:8, function(k) {
  km   <- kmeans(X_scaled, centers = k, nstart = 30, iter.max = 100)
  sil  <- silhouette(km$cluster, dist(X_scaled))
  mean(sil[, 3])
})

sil_df <- tibble(k = 2:8, silhouette = sil_scores)
print(sil_df)


# =============================================================
# 12. FINAL K-MEANS MODEL (k = 3)
# =============================================================

set.seed(40502638)
km_final <- kmeans(X_scaled, centers = 3, nstart = 30, iter.max = 200)

cat("\nCluster sizes:\n")
print(table(km_final$cluster))

cat("\nWithin-cluster SS:\n", km_final$tot.withinss, "\n")
cat("Between-cluster SS:\n", km_final$betweenss, "\n")
cat("Ratio (higher = better separation):", 
    round(km_final$betweenss / km_final$totss, 3), "\n")
# A ratio of ~0.30+ indicates the clusters capture a meaningful
# proportion of the total variance in the data.

# Attach cluster labels to rfm_full
rfm_full <- rfm_full %>%
  mutate(Cluster = km_final$cluster)

# ---- 12a. Cluster visualisation (PCA-reduced 2D) ----
fviz_cluster(km_final, data = X_scaled,
             palette = c("#2C5F8A", "#27AE60", "#C0392B"),
             geom = "point", ellipse.type = "convex",
             ggtheme = theme_minimal(),
             main = "K-Means Cluster Plot (PCA-reduced, k=3)")


# =============================================================
# 13. SEGMENT PROFILING
# =============================================================

# ---- 13a. Raw summary per cluster ----
cluster_profile <- rfm_full %>%
  group_by(Cluster) %>%
  summarise(
    N             = n(),
    Recency_mean  = round(mean(Recency), 1),
    Freq_mean     = round(mean(Frequency), 1),
    Monetary_mean = round(mean(Monetary), 0),
    Income_mean   = round(mean(Income), 0),
    Age_mean      = round(mean(Age), 1),
    HH_Size_mean  = round(mean(HouseholdSize), 2),
    Education_mean= round(mean(Education), 2),
    Married_pct   = round(mean(Married) * 100, 1),
    Coffee_pct    = round(mean(coffee_buyer == "Yes") * 100, 1)
  )

print(cluster_profile)

# ---- 13b. Assign segment names based on profile ----
# Cluster 1 (Active Core Shoppers):
#   Recency ~32 days, Frequency ~5.5, Monetary ~£185, Income ~£50k, Coffee% 61%
#   High-engagement, moderate-income, most likely existing coffee buyers.
#   PRIMARY TARGET for PB coffee launch.
#
# Cluster 3 (Affluent Moderates):
#   Recency ~59 days, Frequency ~3.2, Monetary ~£85, Income ~£148k, Coffee% 34%
#   High-income, moderate-engagement. Lower coffee penetration but higher
#   willingness-to-pay. SECONDARY TARGET for premium PB tier.
#
# Cluster 2 (Lapsed Occasionals):
#   Recency ~102 days, Frequency ~1.4, Monetary ~£30, Coffee% 22%
#   Disengaged, low-value, low coffee affinity. NOT a primary target.

# CORRECTED segment mapping
rfm_full <- rfm_full %>%
  mutate(
    Segment = case_when(
      Cluster == 1 ~ "Active Core Shoppers",  # Income £49k, Recency 32d, Coffee 60%
      Cluster == 2 ~ "Affluent Moderates",    # Income £150k, n=166  ← FIXED
      Cluster == 3 ~ "Lapsed Occasionals",    # Income £51k, Recency 102d ← FIXED
      TRUE ~ "Unknown"
    )
  )
# Verify mapping
print(table(rfm_full$Segment))


# =============================================================
# 14. SEGMENT VISUALISATIONS
# =============================================================

seg_colours <- c(
  "Active Core Shoppers" = "#2C5F8A",
  "Affluent Moderates"   = "#27AE60",
  "Lapsed Occasionals"   = "#C0392B"
)

# ---- 14a. Segment size ----
rfm_full %>%
  count(Segment) %>%
  ggplot(aes(x = reorder(Segment, n), y = n, fill = Segment)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = n), hjust = -0.2, size = 4) +
  scale_fill_manual(values = seg_colours) +
  coord_flip() +
  ylim(0, 500) +
  labs(title = "Customer Segment Sizes", x = NULL, y = "Number of Customers") +
  theme_minimal()

# ---- 14b. RFM radar-style bar chart (normalised means) ----
rfm_plot <- rfm_full %>%
  group_by(Segment) %>%
  summarise(
    Recency   = mean(Recency),
    Frequency = mean(Frequency),
    Monetary  = mean(Monetary),
    Income    = mean(Income),
    Age       = mean(Age)
  ) %>%
  pivot_longer(-Segment, names_to = "Metric", values_to = "Value") %>%
  group_by(Metric) %>%
  mutate(Value_norm = (Value - min(Value)) / (max(Value) - min(Value) + 1e-9))

ggplot(rfm_plot, aes(x = Metric, y = Value_norm, fill = Segment)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = seg_colours) +
  scale_y_continuous(labels = percent) +
  labs(title = "Normalised Segment Profiles (RFM + Demographics)",
       x = NULL, y = "Relative Score (normalised)", fill = "Segment") +
  theme_minimal() +
  theme(legend.position = "bottom")

# ---- 14c. Monetary distribution by segment ----
ggplot(rfm_full, aes(x = Segment, y = Monetary, fill = Segment)) +
  geom_boxplot(show.legend = FALSE, outlier.alpha = 0.3) +
  scale_fill_manual(values = seg_colours) +
  scale_y_continuous(labels = comma) +
  coord_cartesian(ylim = c(0, 600)) +
  labs(title = "Total Spend Distribution by Segment",
       x = NULL, y = "Total Spend (£)") +
  theme_minimal()

# ---- 14d. Income distribution by segment ----
ggplot(rfm_full, aes(x = Income, fill = Segment)) +
  geom_histogram(bins = 20, alpha = 0.7, position = "identity") +
  scale_fill_manual(values = seg_colours) +
  facet_wrap(~Segment, ncol = 1) +
  scale_x_continuous(labels = comma) +
  labs(title = "Income Distribution by Segment",
       x = "Annual Household Income (£k)", y = "Count") +
  theme_minimal() +
  theme(legend.position = "none")

# ---- 14e. Coffee buyer rate by segment ----
rfm_full %>%
  group_by(Segment, coffee_buyer) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(Segment) %>%
  mutate(pct = n / sum(n)) %>%
  filter(coffee_buyer == "Yes") %>%
  ggplot(aes(x = reorder(Segment, pct), y = pct, fill = Segment)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = percent(pct, accuracy = 0.1)), hjust = -0.2, size = 4) +
  scale_fill_manual(values = seg_colours) +
  scale_y_continuous(labels = percent, limits = c(0, 0.8)) +
  coord_flip() +
  labs(title = "Coffee Buyer Rate by Segment",
       x = NULL, y = "% of Segment Who Bought Coffee") +
  theme_minimal()

# ---- 14f. Age vs. Monetary scatter coloured by segment ----
ggplot(rfm_full %>% filter(Monetary < 600),
       aes(x = Age, y = Monetary, colour = Segment)) +
  geom_point(alpha = 0.4, size = 1.8) +
  scale_colour_manual(values = seg_colours) +
  scale_y_continuous(labels = comma) +
  labs(title = "Age vs. Total Spend by Segment",
       x = "Age", y = "Total Spend (£)", colour = "Segment") +
  theme_minimal()


# =============================================================
# 15. CONJOINT ANALYSIS: TOP-RATED PRODUCT CONFIGURATIONS
# =============================================================

# Average rating by product profile (all 16 profiles)
conjoint_profile_avg <- conjoint %>%
  group_by(productNo, format, strength, origin, sustainability, price) %>%
  summarise(mean_rating = round(mean(rating), 3), .groups = "drop") %>%
  arrange(desc(mean_rating))

cat("\nTop 10 product profiles by mean rating:\n")
print(conjoint_profile_avg %>% head(10))

# Part-worth summary: mean rating per attribute level
cat("\n--- Part-worths (average rating by attribute level) ---\n")

cat("\nFormat:\n")
print(conjoint %>% group_by(format) %>%
        summarise(mean_rating = round(mean(rating),3)) %>% arrange(desc(mean_rating)))

cat("\nStrength:\n")
print(conjoint %>% group_by(strength) %>%
        summarise(mean_rating = round(mean(rating),3)) %>% arrange(desc(mean_rating)))

cat("\nOrigin:\n")
print(conjoint %>% group_by(origin) %>%
        summarise(mean_rating = round(mean(rating),3)) %>% arrange(desc(mean_rating)))

cat("\nSustainability:\n")
print(conjoint %>% group_by(sustainability) %>%
        summarise(mean_rating = round(mean(rating),3)) %>% arrange(desc(mean_rating)))

cat("\nPrice:\n")
print(conjoint %>% group_by(price) %>%
        summarise(mean_rating = round(mean(rating),3)) %>% arrange(desc(mean_rating)))

# ---- 16a. Heatmap: Format x Origin mean ratings ----
conjoint %>%
  group_by(format, origin) %>%
  summarise(mean_rating = mean(rating), .groups = "drop") %>%
  ggplot(aes(x = origin, y = format, fill = mean_rating)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  geom_text(aes(label = round(mean_rating, 2)), size = 4) +
  scale_fill_gradient(low = "#FDE0DC", high = "#C0392B",
                      name = "Mean\nRating") +
  labs(title = "Mean Purchase Likelihood: Format × Origin",
       x = "Origin", y = "Format") +
  theme_minimal()

# ---- 16b. Price sensitivity line plot ----
conjoint %>%
  group_by(price) %>%
  summarise(mean_rating = mean(rating)) %>%
  ggplot(aes(x = price, y = mean_rating)) +
  geom_line(colour = "#2C5F8A", linewidth = 1.3) +
  geom_point(size = 4, colour = "#2C5F8A") +
  geom_label(aes(label = round(mean_rating, 2)), nudge_y = 0.05, size = 3.5) +
  scale_x_continuous(breaks = 3:6, labels = paste0("£", 3:6)) +
  labs(title = "Price Sensitivity: Mean Rating by Price Point",
       x = "Price", y = "Mean Purchase Likelihood (1-7)") +
  theme_minimal()


# =============================================================
# 17. TARGET SEGMENT SELECTION & JUSTIFICATION
# =============================================================

# SELECTED TARGET: Active Core Shoppers
#
# Rationale:
# 1. Largest segment with meaningful coffee penetration (363 customers, 61% coffee buyers)
# 2. Highest engagement: most recent (32 days), highest frequency (5.5 visits),
#    highest spend (£185) of all three segments
# 3. Moderate income (£50k) aligns with £4-5 PB price positioning
#    identified in conjoint analysis
# 4. Average age 55 matches mature preference for quality and routine
# 5. 62% married, HH size 2.76 - household buyers, not solo single-use
#
# Affluent Moderates noted as SECONDARY TARGET for a potential premium tier:
#   Income £148k, but lower coffee penetration (34%) and lower engagement
#   suggest they are not yet habitual coffee buyers in this store.
#   They represent an acquisition opportunity rather than conversion.

target_segment <- rfm_full %>%
  filter(Segment == "Active Core Shoppers")

cat("\nTarget segment summary:\n")
print(summary(target_segment %>% select(Recency, Frequency, Monetary, Income, Age)))


# ---- 18. Segmented data ----
# Reuse the in-memory segmented customer table from Section 13.
rfm_seg <- rfm_full

# Apply corrected segment labels (fixes Cluster 2/3 swap from Script 02)
rfm_seg <- rfm_seg %>%
  mutate(
    Segment = case_when(
      Cluster == 1 ~ "Active Core Shoppers",
      Cluster == 2 ~ "Affluent Moderates",
      Cluster == 3 ~ "Lapsed Occasionals",
      TRUE ~ "Unknown"
    )
  )

target <- rfm_seg %>% filter(Segment == "Active Core Shoppers")
cat("Target segment size:", nrow(target), "\n")


# =============================================================
# 19. CONJOINT ATTRIBUTE IMPORTANCE
# =============================================================

attr_importance <- tibble(
  Attribute   = c("Format", "Price", "Sustainability", "Strength", "Origin"),
  Importance  = c(1.596, 1.098, 0.322, 0.281, 0.270)
) %>%
  mutate(Importance_pct = Importance / sum(Importance) * 100)

cat("\nAttribute Importance (conjoint range method):\n")
print(attr_importance)

# ---- 19.1: Attribute importance bar chart ----
ggplot(attr_importance,
       aes(x = reorder(Attribute, Importance_pct), y = Importance_pct)) +
  geom_col(fill = "#2C5F8A") +
  geom_text(aes(label = paste0(round(Importance_pct, 1), "%")),
            hjust = -0.15, size = 4) +
  coord_flip() +
  scale_y_continuous(limits = c(0, 55), labels = function(x) paste0(x, "%")) +
  labs(title = "Conjoint Attribute Importance",
       subtitle = "Percentage of total purchase decision driven by each attribute",
       x = NULL, y = "Relative Importance (%)") +
  theme_minimal(base_size = 12)

# ---- 19.2: Part-worth bar charts (one per attribute) ----

# Format part-worths
pw_format <- conjoint %>%
  group_by(format) %>%
  summarise(mean_rating = mean(rating)) %>%
  mutate(format = factor(format, levels = c("Whole bean","Ground","Instant","Capsule")))

p1 <- ggplot(pw_format, aes(x = format, y = mean_rating, fill = format)) +
  geom_col(show.legend = FALSE) +
  scale_fill_manual(values = c("#D6EAF8","#85C1E9","#2980B9","#1A5276")) +
  geom_text(aes(label = round(mean_rating, 2)), vjust = -0.4, size = 3.5) +
  ylim(0, 6.5) +
  labs(title = "Format", x = NULL, y = "Mean Rating") +
  theme_minimal()

# Price part-worths
pw_price <- conjoint %>%
  group_by(price) %>%
  summarise(mean_rating = mean(rating))

p2 <- ggplot(pw_price, aes(x = factor(price), y = mean_rating)) +
  geom_col(fill = "#C0392B") +
  geom_text(aes(label = round(mean_rating, 2)), vjust = -0.4, size = 3.5) +
  scale_x_discrete(labels = paste0("£", 3:6)) +
  ylim(0, 6.5) +
  labs(title = "Price", x = NULL, y = "Mean Rating") +
  theme_minimal()

# Sustainability part-worths
pw_sust <- conjoint %>%
  group_by(sustainability) %>%
  summarise(mean_rating = mean(rating))

p3 <- ggplot(pw_sust, aes(x = sustainability, y = mean_rating, fill = sustainability)) +
  geom_col(show.legend = FALSE) +
  scale_fill_manual(values = c("No" = "#E74C3C", "Yes" = "#27AE60")) +
  geom_text(aes(label = round(mean_rating, 2)), vjust = -0.4, size = 3.5) +
  ylim(0, 6.5) +
  labs(title = "Sustainability", x = NULL, y = "Mean Rating") +
  theme_minimal()

# Origin part-worths
pw_origin <- conjoint %>%
  group_by(origin) %>%
  summarise(mean_rating = mean(rating)) %>%
  mutate(origin = factor(origin,
                         levels = c("House blend","100% Arabica blend","Single-origin")))

p4 <- ggplot(pw_origin, aes(x = origin, y = mean_rating)) +
  geom_col(fill = "#7D3C98") +
  geom_text(aes(label = round(mean_rating, 2)), vjust = -0.4, size = 3.5) +
  ylim(0, 6.5) +
  labs(title = "Origin", x = NULL, y = "Mean Rating") +
  theme_minimal() +
  theme(axis.text.x = element_text(size = 8))

grid.arrange(p1, p2, p3, p4, ncol = 2,
             top = "Part-Worth Utilities by Attribute Level")


# =============================================================
# 20. COMPETITIVE PERCEPTUAL POSITIONING
# =============================================================

# Brand-level average perceptual scores
brand_perception <- attributes %>%
  group_by(brand) %>%
  summarise(
    taste_quality            = mean(taste_quality),
    premium                  = mean(premium),
    convenience              = mean(convenience),
    authenticity             = mean(authenticity),
    perceived_sustainability = mean(perceived_sustainability),
    avg_price                = mean(price),
    avg_price_100g           = mean(price_100g)
  )

# Define proposed PB product position
# Based on conjoint findings: Capsule, Dark, 100% Arabica, £4.49
# Projected perceptual scores: positioned above TescoFinest on taste
# and premium, below illy/Taylors (aspirational competitors)
pb_position <- tibble(
  brand                    = "PB Launch",
  taste_quality            = 5.20,  # Above TescoFinest (3.32), below Taylors (4.67)
  premium                  = 3.80,  # Accessible premium: above TescoFinest (2.23)
  convenience              = 5.50,  # Capsule format is high convenience
  authenticity             = 4.80,  # 100% Arabica origin claim drives this
  perceived_sustainability = 5.00,  # Sustainability claim on-pack
  avg_price                = 4.49,
  avg_price_100g           = NA_real_
)

brand_all <- bind_rows(brand_perception, pb_position)

# ---- 20.1. Perceptual map: Taste Quality vs. Premium Perception ----
ggplot(brand_all,
       aes(x = taste_quality, y = premium, colour = brand, size = brand == "PB Launch")) +
  geom_point() +
  geom_text_repel(aes(label = brand), size = 3.5,
                  box.padding = 0.4, max.overlaps = 15) +
  scale_colour_manual(values = c(
    "PB Launch"   = "#E74C3C",
    "Costa"       = "#2C5F8A",
    "KENCO"       = "#8E44AD",
    "Lavazza"     = "#27AE60",
    "Nescafe"     = "#F39C12",
    "Starbucks"   = "#1ABC9C",
    "Taylors"     = "#E67E22",
    "TescoFinest" = "#95A5A6",
    "illy"        = "#2980B9"
  )) +
  scale_size_manual(values = c("TRUE" = 5, "FALSE" = 3)) +
  annotate("rect", xmin = 4.8, xmax = 5.8, ymin = 3.2, ymax = 4.5,
           alpha = 0.08, fill = "#E74C3C", colour = "#E74C3C",
           linetype = "dashed") +
  annotate("text", x = 5.3, y = 4.6, label = "Target space",
           colour = "#E74C3C", size = 3.5) +
  labs(title = "Perceptual Map: Taste Quality vs. Premium Perception",
       subtitle = "Red point = proposed PB product positioning",
       x = "Taste Quality (1-7)", y = "Premium Perception (1-7)") +
  theme_minimal() +
  theme(legend.position = "none")

# ---- 20.2. Competitive price-value map ----
# Price vs. taste quality: reveals value gaps in the market
ggplot(brand_all %>% filter(!is.na(avg_price)),
       aes(x = avg_price, y = taste_quality, colour = brand,
           size = brand == "PB Launch")) +
  geom_point() +
  geom_text_repel(aes(label = brand), size = 3.5,
                  box.padding = 0.4, max.overlaps = 15) +
  geom_vline(xintercept = 4.49, linetype = "dashed",
             colour = "#E74C3C", alpha = 0.6) +
  scale_colour_manual(values = c(
    "PB Launch"   = "#E74C3C",
    "Costa"       = "#2C5F8A",
    "KENCO"       = "#8E44AD",
    "Lavazza"     = "#27AE60",
    "Nescafe"     = "#F39C12",
    "Starbucks"   = "#1ABC9C",
    "Taylors"     = "#E67E22",
    "TescoFinest" = "#95A5A6",
    "illy"        = "#2980B9"
  )) +
  scale_size_manual(values = c("TRUE" = 5, "FALSE" = 3)) +
  annotate("text", x = 4.55, y = 1.5, label = "£4.49 PB price",
           colour = "#E74C3C", size = 3.2, hjust = 0) +
  labs(title = "Price vs. Taste Quality: Competitive Positioning Map",
       subtitle = "Dashed line = proposed PB price point (£4.49)",
       x = "Average Package Price (£)", y = "Mean Taste Quality (1-7)") +
  theme_minimal() +
  theme(legend.position = "none")

# ---- 20.3. Spider/radar chart data for PB vs. TescoFinest vs. Taylors ----
# Using bar chart as alternative to radar (cleaner for academic reports)
comparison_brands <- c("PB Launch", "TescoFinest", "Taylors", "Lavazza")

spider_data <- brand_all %>%
  filter(brand %in% comparison_brands) %>%
  select(brand, taste_quality, premium, convenience,
         authenticity, perceived_sustainability) %>%
  pivot_longer(-brand, names_to = "Dimension", values_to = "Score") %>%
  mutate(Dimension = recode(Dimension,
                            "taste_quality"            = "Taste Quality",
                            "premium"                  = "Premium",
                            "convenience"              = "Convenience",
                            "authenticity"             = "Authenticity",
                            "perceived_sustainability" = "Sustainability"
  ))

ggplot(spider_data, aes(x = Dimension, y = Score, fill = brand)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c(
    "PB Launch"   = "#E74C3C",
    "TescoFinest" = "#95A5A6",
    "Taylors"     = "#E67E22",
    "Lavazza"     = "#27AE60"
  )) +
  geom_hline(yintercept = 5.0, linetype = "dashed", colour = "grey40", alpha = 0.5) +
  scale_y_continuous(limits = c(0, 7)) +
  labs(title = "Brand Perceptual Comparison: PB Launch vs. Key Competitors",
       subtitle = "Dashed line = score of 5 (above mid-point)",
       x = NULL, y = "Mean Score (1-7)", fill = "Brand") +
  theme_minimal() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(size = 10))


# =============================================================
# 21. PRODUCT (1st P)
# =============================================================

# PB PRODUCT SPECIFICATION
# Name:    [Retailer] Arabica Dark Roast Capsules
# Format:  Capsule (highest conjoint rating: 5.46)
# Roast:   Dark (highest strength rating: 4.62)
# Origin:  100% Arabica blend (paired with Capsule: 5.83 in heatmap)
# Claim:   Sustainability YES (+0.32 uplift in conjoint)
# Servings: 10-capsule pack (matches Costa capsule packs in market)
# Price:   £4.49

cat("\n=== PB Product Configuration Score ===\n")
pb_config <- conjoint %>%
  filter(format == "Capsule",
         strength == "Dark",
         origin == "100% Arabica blend",
         sustainability == "Yes",
         price == 4) %>%
  summarise(mean_rating = mean(rating),
            n_respondents = n(),
            pct_rating_5plus = mean(rating >= 5) * 100)
print(pb_config)

# ---- 21.1: Top 10 product profiles ranked ----
conjoint %>%
  group_by(format, strength, origin, sustainability, price) %>%
  summarise(mean_rating = mean(rating), .groups = "drop") %>%
  arrange(desc(mean_rating)) %>%
  head(10) %>%
  mutate(
    Rank    = row_number(),
    Profile = paste(format, strength, origin, sep = " | "),
    label   = paste0("£", price, " | Sus: ", sustainability),
    is_pb   = (format == "Capsule" & strength == "Dark" &
                 origin == "100% Arabica blend" & sustainability == "Yes" & price == 4)
  ) %>%
  ggplot(aes(x = reorder(paste0("#", Rank, ": ", Profile), mean_rating),
             y = mean_rating,
             fill = is_pb)) +
  geom_col() +
  geom_text(aes(label = round(mean_rating, 2)), hjust = -0.15, size = 3.5) +
  scale_fill_manual(values = c("TRUE" = "#E74C3C", "FALSE" = "#85C1E9"),
                    labels = c("Other profiles", "Proposed PB product"),
                    name = NULL) +
  coord_flip() +
  ylim(0, 7) +
  labs(title = "Top 10 Conjoint Product Profiles by Mean Rating",
       subtitle = "Red bar = proposed PB product configuration",
       x = NULL, y = "Mean Purchase Likelihood (1-7)") +
  theme_minimal() +
  theme(legend.position = "bottom")


# =============================================================
# 22. PRICE (2nd P)
# =============================================================

# ---- 22.1: Price sensitivity with PB price annotated ----
conjoint %>%
  group_by(price) %>%
  summarise(mean_rating = mean(rating)) %>%
  ggplot(aes(x = price, y = mean_rating)) +
  geom_line(colour = "#2C5F8A", linewidth = 1.3) +
  geom_point(size = 4, colour = "#2C5F8A") +
  geom_label(aes(label = round(mean_rating, 2)), nudge_y = 0.07, size = 3.5) +
  geom_vline(xintercept = 4.49, linetype = "dashed",
             colour = "#E74C3C", linewidth = 1) +
  annotate("text", x = 4.55, y = 4.0,
           label = "PB Price Point: £4.49",
           colour = "#E74C3C", hjust = 0, size = 3.5) +
  scale_x_continuous(breaks = 3:6, labels = paste0("£", 3:6),
                     limits = c(2.9, 6.5)) +
  labs(title = "Price Sensitivity: Consumer Purchase Likelihood",
       subtitle = "Conjoint mean ratings by price point (n=200 respondents)",
       x = "Price", y = "Mean Purchase Likelihood (1-7)") +
  theme_minimal()

# ---- 22.2: Competitive price benchmarking ----
price_bench <- bind_rows(
  attributes %>%
    group_by(brand) %>%
    summarise(avg_price = mean(price)) %>%
    rename(Label = brand),
  tibble(Label = "PB Launch", avg_price = 4.49)
) %>%
  mutate(is_pb = Label == "PB Launch")

ggplot(price_bench,
       aes(x = reorder(Label, avg_price), y = avg_price, fill = is_pb)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = paste0("£", round(avg_price, 2))),
            hjust = -0.15, size = 3.8) +
  scale_fill_manual(values = c("FALSE" = "#85C1E9", "TRUE" = "#E74C3C")) +
  coord_flip() +
  ylim(0, 10) +
  labs(title = "Price Benchmarking: PB Launch vs. Branded Competitors",
       subtitle = "Average package price (£) by brand",
       x = NULL, y = "Average Package Price (£)") +
  theme_minimal()

# ---- 22.3: Price per 100g comparison (value metric) ----
price100g_bench <- bind_rows(
  attributes %>%
    group_by(brand) %>%
    summarise(avg_price_100g = mean(price_100g)) %>%
    rename(Label = brand),
  tibble(Label = "PB Launch", avg_price_100g = 2.25)
  # 10 capsules x 7g = 70g per pack; £4.49 / 70g x 100 = £2.25 per 100g
) %>%
  mutate(is_pb = Label == "PB Launch")

ggplot(price100g_bench,
       aes(x = reorder(Label, avg_price_100g), y = avg_price_100g, fill = is_pb)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = paste0("£", round(avg_price_100g, 2))),
            hjust = -0.15, size = 3.8) +
  scale_fill_manual(values = c("FALSE" = "#85C1E9", "TRUE" = "#E74C3C")) +
  coord_flip() +
  ylim(0, 10) +
  labs(title = "Price per 100g: PB Launch vs. Competitors",
       subtitle = "Lower = better value per gram; PB = £2.25/100g (competitive against Taylors at £2.88)",
       x = NULL, y = "Price per 100g (£)") +
  theme_minimal()


# =============================================================
# 24. PLACE (3rd P)
# =============================================================

# ---- 24.1: Monthly coffee revenue trend ----
coffee <- retail %>%
  filter(ProductCategory == "Coffee") %>%
  mutate(TotalSpend = UnitPrice * Quantity,
         Month = floor_date(InvoiceDate, "month"))

monthly_coffee <- coffee %>%
  group_by(Month) %>%
  summarise(
    Revenue      = sum(TotalSpend),
    Transactions = n_distinct(InvoiceNo),
    AvgBasket    = Revenue / Transactions
  )

ggplot(monthly_coffee, aes(x = Month)) +
  geom_col(aes(y = Revenue), fill = "#2C5F8A", alpha = 0.8) +
  geom_line(aes(y = Transactions * 20), colour = "#E74C3C",
            linewidth = 1.2) +
  geom_point(aes(y = Transactions * 20), colour = "#E74C3C", size = 3) +
  scale_y_continuous(
    name = "Revenue (£)",
    labels = comma,
    sec.axis = sec_axis(~ . / 20, name = "Number of Transactions")
  ) +
  scale_x_date(date_labels = "%b %Y", date_breaks = "1 month") +
  labs(title = "Monthly Coffee Revenue and Transaction Volume",
       subtitle = "Bars = revenue (left axis); Line = transactions (right axis)",
       x = NULL) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# ---- 24.2: Coffee purchase frequency distribution (Active Core vs. others) ----
rfm_coffee <- rfm_seg %>%
  filter(coffee_buyer == "Yes") %>%
  left_join(
    retail %>%
      filter(ProductCategory == "Coffee") %>%
      group_by(CustomerID) %>%
      summarise(coffee_freq = n_distinct(InvoiceNo)),
    by = "CustomerID"
  )

ggplot(rfm_coffee, aes(x = coffee_freq, fill = Segment)) +
  geom_histogram(bins = 6, position = "dodge", colour = "white") +
  scale_fill_manual(values = c(
    "Active Core Shoppers" = "#2C5F8A",
    "Affluent Moderates"   = "#27AE60",
    "Lapsed Occasionals"   = "#C0392B"
  )) +
  labs(title = "Coffee Purchase Frequency by Segment",
       subtitle = "Number of invoices containing coffee per customer",
       x = "Coffee Purchase Occasions", y = "Number of Customers",
       fill = "Segment") +
  theme_minimal() +
  theme(legend.position = "bottom")


# =============================================================
# 25. PROMOTION (4th P)
# =============================================================

# ---- 25.1: RFM segment targeting matrix ----
# Visualise which segments to target with which promotional tactic

promo_matrix <- tibble(
  Segment  = c("Active Core Shoppers","Active Core Shoppers","Active Core Shoppers",
               "Affluent Moderates","Lapsed Occasionals"),
  Tactic   = c("Loyalty App Trial Offer",
               "In-Store Shelf Placement",
               "Clubcard Double Points",
               "Premium Sampling Event",
               "Reactivation Email"),
  Priority = c(5, 5, 4, 3, 2),
  Channel  = c("Digital","In-Store","Digital","In-Store","Email")
)

ggplot(promo_matrix,
       aes(x = Tactic, y = Segment, fill = Priority)) +
  geom_tile(colour = "white", linewidth = 1) +
  geom_text(aes(label = paste0("Priority: ", Priority)), size = 3.5) +
  scale_fill_gradient(low = "#D6EAF8", high = "#1A5276",
                      name = "Priority\n(1=Low, 5=High)") +
  labs(title = "Promotional Tactic Priority Matrix",
       subtitle = "By target segment and channel",
       x = NULL, y = NULL) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 25, hjust = 1, size = 9))

# ---- 25.2: Revenue opportunity: PB conversion scenario ----
# How much revenue is at stake if we convert X% of Active Core non-coffee buyers?

active_core_total       <- nrow(target)
active_core_coffee      <- sum(target$coffee_buyer == "Yes")
active_core_non_coffee  <- active_core_total - active_core_coffee

# Assumptions:
#   PB price: £4.49 per 10-capsule pack
#   Average purchase frequency per converted customer: 3 times/year
#   Margin: 35% (typical PB margin in UK grocery)

pb_price    <- 4.49
freq_annual <- 3
margin_pct  <- 0.35

conversion_scenarios <- tibble(
  Conversion_Rate   = c(0.05, 0.10, 0.15, 0.20, 0.25),
  New_Customers     = round(active_core_non_coffee * c(0.05,0.10,0.15,0.20,0.25)),
  Annual_Revenue    = round(active_core_non_coffee * c(0.05,0.10,0.15,0.20,0.25) *
                              pb_price * freq_annual),
  Annual_Margin     = round(active_core_non_coffee * c(0.05,0.10,0.15,0.20,0.25) *
                              pb_price * freq_annual * margin_pct)
)

cat("\n=== Revenue Opportunity: Active Core Non-Coffee Buyers ===\n")
cat("Active Core non-coffee buyers:", active_core_non_coffee, "\n")
print(conversion_scenarios)

ggplot(conversion_scenarios,
       aes(x = Conversion_Rate * 100, y = Annual_Revenue)) +
  geom_col(fill = "#27AE60") +
  geom_text(aes(label = paste0("£", comma(Annual_Revenue))),
            vjust = -0.4, size = 3.8) +
  geom_line(aes(y = Annual_Margin), colour = "#E74C3C",
            linewidth = 1.2) +
  geom_point(aes(y = Annual_Margin), colour = "#E74C3C", size = 3) +
  scale_x_continuous(labels = function(x) paste0(x, "%"),
                     breaks = c(5,10,15,20,25)) +
  scale_y_continuous(labels = comma, limits = c(0, 3500)) +
  annotate("text", x = 22, y = 2800,
           label = "Red line = gross margin (35%)",
           colour = "#E74C3C", size = 3.5) +
  labs(title = "PB Coffee Revenue Opportunity: Conversion Scenarios",
       subtitle = paste0("Active Core non-coffee buyers = ", active_core_non_coffee,
                         " | PB price = £4.49 | Avg. 3 purchases/year"),
       x = "Conversion Rate of Active Core Non-Buyers (%)",
       y = "Estimated Annual Revenue (£)") +
  theme_minimal()


# =============================================================
# 26. 4P SUMMARY TABLE (for report)
# =============================================================

cat("\n")
cat("=================================================================\n")
cat("4P MARKETING MIX SUMMARY - PB ARABICA DARK ROAST CAPSULES\n")
cat("=================================================================\n")

cat("\nPRODUCT:\n")
cat("  Format:       Capsule (10-pack)\n")
cat("  Roast:        Dark\n")
cat("  Origin:       100% Arabica blend\n")
cat("  Sustainability: Yes (Rainforest Alliance / Fairtrade claim)\n")
cat("  Packaging:    Dark matte packaging, gold accent, minimal design\n")
cat("  Conjoint score: 5.975 / 7.0 (highest of 16 profiles tested)\n")

cat("\nPRICE:\n")
cat("  Retail price:     £4.49 (10-capsule pack)\n")
cat("  Price per 100g:   £2.25 (competitive vs. Taylors at £2.88)\n")
cat("  Positioning:      Accessible premium; above TescoFinest (£4.50)\n")
cat("  Branded benchmark: Starbucks capsules (£4.60), Costa (£3.50)\n")
cat("  Strategy:         Psychological pricing below £5 threshold\n")

cat("\nPLACE:\n")
cat("  In-store: Eye-level placement in Coffee aisle, section-end\n")
cat("  Online:   Homepage feature; loyalty app carousel\n")
cat("  Pack size: 10-capsule starter pack (low risk first purchase)\n")
cat("  Seasonal: Promotional endcap in January (peak coffee month)\n")

cat("\nPROMOTION:\n")
cat("  Loyalty app:    Trial offer - Buy 1 get Clubcard bonus points\n")
cat("  In-store:       Shelf wobbler + tasting station (2-week launch)\n")
cat("  Digital:        Targeted email to Active Core coffee buyers\n")
cat("  Social media:   Sustainability and origin story content\n")
cat("  Timing:         September 2025 launch ahead of autumn/winter\n")


# =============================================================
# EXPORT SCRIPT: Save all files to Desktop
# =============================================================

#documents <- "outputs"

#write_csv(retail,               file.path(documents, "retail_clean.csv"))
#write_csv(rfm_full,             file.path(documents, "segmented_customers.csv"))
#write_csv(conjoint,             file.path(documents, "conjoint_clean.csv"))
#write_csv(attr_importance,      file.path(documents, "attribute_importance.csv"))
#write_csv(brand_perception,     file.path(documents, "brand_perception.csv"))
#write_csv(conversion_scenarios, file.path(documents, "revenue_scenarios.csv"))

#brand_perception_full <- brand_perception %>%
  #bind_rows(tibble(
    #brand                    = "PB Launch",
    #taste_quality            = 5.20,
    #premium                  = 3.80,
    #convenience              = 5.50,
    #authenticity             = 4.80,
    #perceived_sustainability = 5.00,
    #avg_price                = 4.49,
    #avg_price_100g           = 2.25
  #))

#cat("All files saved to:", documents, "\n")
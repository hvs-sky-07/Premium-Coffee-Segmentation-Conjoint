# Premium Private-Label Coffee Strategy

A data-driven launch plan for a UK grocery retailer's premium own-brand coffee, combining customer segmentation, conjoint analysis and perceptual mapping in R and Power BI.

![Power BI segmentation dashboard](images/powerbi_segmentation_dashboard.png)

## Results at a glance

| Measure | Result |
|---|---|
| Customers segmented | 924, using RFM and demographics |
| Target segment | Active Core Shoppers: 365 customers (39.5%), 60% buy coffee |
| What drives choice | Format 44.7% and price 30.8% of purchase decisions |
| Best product | Capsule, dark roast, 100% Arabica, sustainability claim: rated 5.98 / 7 |
| Recommended price | £4.49 per 10-capsule pack (£2.25 per 100g) |

## Business problem

The retailer wants to launch a premium private-label coffee. Which customers should it target, what product should it make, how should it price it, and where does it fit against branded competitors?

## Data

Five datasets provided for the module: about 5,000 retail transactions, prospect customer profiles, a conjoint survey (200 respondents rating 16 product profiles), product profiles, and brand perception scores. The data is not included; see [`data/README.md`](data/README.md).

## Approach

1. **Data cleaning:** removed duplicates, flagged price and quantity outliers (including a 1,930-unit trade purchase), and built customer-level RFM (recency, frequency, monetary) measures.
2. **Segmentation:** k-means clustering on log-transformed RFM and demographic variables, with k chosen by elbow and silhouette methods, giving three segments: Active Core Shoppers, Affluent Moderates and Lapsed Occasionals.
3. **Conjoint analysis:** attribute importance and part-worths for format, price, sustainability, strength and origin.
4. **Perceptual mapping:** positioned the proposed product against Costa, illy, Lavazza, Starbucks, Taylors, Tesco Finest and others on taste and premium perception.
5. **Marketing mix:** a full 4P plan, plus revenue scenarios for converting non-coffee buyers in the target segment.

## Key findings

![Top conjoint product profiles](images/top_conjoint_profiles.png)

- **Active Core Shoppers** are the best target: the most recent, most frequent and highest-spending segment, with the highest coffee purchase rate.
- **Format and price** account for three-quarters of purchase decisions, so the product decision matters more than branding.
- **Capsule, dark roast, 100% Arabica with a sustainability claim** was the top-rated of 16 profiles, and 92.5% of respondents rated it 5 or above.
- **£4.49** keeps the product below the £5 psychological threshold, while £2.25 per 100g stays competitive against Taylors.

## Tools

R · tidyverse · cluster · factoextra · ggplot2 · ggrepel · Power BI

## Repository structure

```
├── R/coffee_segmentation_conjoint.R   # cleaning, RFM, k-means, conjoint, positioning, 4P
├── data/README.md                     # description of the five datasets
├── report/                            # full written report (PDF)
└── images/                            # figures used in this README
```

## How to run

1. Place the five data files in `data/` (see [`data/README.md`](data/README.md)).
2. Install the packages listed at the top of the script.
3. Run `R/coffee_segmentation_conjoint.R` from the repository root.

## Report

The full report, including the literature review, segment profiles and 4P recommendations, is in [`report/`](report/Premium_Private_Label_Coffee_Strategy.pdf).

---

MSc Business Analytics coursework, Marketing Analytics module, Queen's University Belfast (2026). By [Harsh Vikram Singh](https://www.linkedin.com/in/harsh-vikram-singh-20b455241/).

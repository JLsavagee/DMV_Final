# =============================================================================
# Olist final project: EXPLORATORY DATA ANALYSIS
#
# Research question: To what extent is seller fulfilment performance associated
# with customer satisfaction at Olist? How can a seller scorecard help managers
# identify and prioritise sellers who need intervention?
#
# Run Olist_Data_Preparation.R first. This script reads its three outputs from
# clean_data/ (orders_full, items_full, seller_scorecard).
#
# Structure (one section per idea for the report):
#   E1  The data at a glance: distributions and concentration
#   E2  Fulfilment -> satisfaction (order level)
#   E3  Is it the seller? Handover delays vs carrier delays
#   E4  Fulfilment -> satisfaction (seller level)
#   (E5 repeat purchasing removed: no longer part of the research question)
#   E6  Fulfilment -> revenue, and the prioritisation matrix
#   E7  Context and confounders: time, multi-seller orders
#   E8  A simple model that controls for confounders
#   E9  Robustness of the scorecard (threshold sensitivity)
#   E10 Export summaries for Tableau
# =============================================================================

# Packages loaded one by one instead of library(tidyverse), because
# tidyverse >= 2.0 also attaches lubridate. Dates use base R only.
library(dplyr)
library(readr)
library(tidyr)
library(ggplot2)
library(purrr)
library(scales)
setwd("/Users/helgeharris/Desktop/DMAV FINAL PROJECT")

orders_full      <- read_csv("clean_data/orders_full.csv")
items_full       <- read_csv("clean_data/items_full.csv")
seller_scorecard <- read_csv("clean_data/seller_scorecard.csv")

theme_set(theme_minimal(base_size = 12))
dir.create("figures", showWarnings = FALSE)

# Analysis sets used throughout
delivered <- orders_full %>% filter(measurable, !is.na(review_score))   # orders with valid dates + review
sellers30 <- seller_scorecard %>% filter(enough_data)                    # sellers with >= 30 orders


# ---- E1. The data at a glance -----------------------------------------------
# Concepts: skewed distributions, median vs mean, log scales, concentration.

# Review scores are J-shaped: mostly 5s, a bump at 1. Means hide this, so we
# also report the share of low (1-2) reviews.
delivered %>%
  count(review_score) %>%
  mutate(share = n / sum(n)) %>%
  ggplot(aes(factor(review_score), share)) +
  geom_col(fill = "steelblue") +
  scale_y_continuous(labels = percent) +
  labs(title = "Most customers give 5 stars, but 1 in 10 gives 1 or 2",
       x = "Review score", y = "Share of delivered orders")
ggsave("figures/E1_review_distribution.png", width = 7, height = 4, bg = "white")

# Delivery time vs the promised date (negative = early) note: handover date instead?
delivered %>%
  filter(between(days_late, -40, 30)) %>%
  ggplot(aes(days_late, fill = days_late > 0)) +
  geom_histogram(binwidth = 1) +
  scale_fill_manual(values = c("grey60", "firebrick"), labels = c("On time", "Late")) +
  labs(title = "Olist usually delivers well before the promised date",
       x = "Days late (delivered minus estimated date)", y = "Orders", fill = NULL)
ggsave("figures/E1_days_late.png", width = 7, height = 4, bg = "white")

delivered %>% summarise(mean_days_late = mean(days_late), median_days_late = median(days_late),
                        late_share = mean(is_late))

# Seller concentration (Pareto): how much revenue do the top sellers make?
# note: how many sellers make up the share of bad customer reviews,
# is it clustered, or evenly spread out?
seller_scorecard %>%
  arrange(desc(revenue)) %>%
  mutate(seller_share  = row_number() / n(),
         revenue_share = cumsum(revenue) / sum(revenue, na.rm = TRUE)) %>%
  ggplot(aes(seller_share, revenue_share)) +
  geom_line(linewidth = 1, colour = "steelblue") +
  geom_abline(linetype = "dashed", colour = "grey50") +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(labels = percent) +
  labs(title = "A small group of sellers earns most of the revenue",
       x = "Share of sellers (largest first)", y = "Cumulative share of revenue")
ggsave("figures/E1_seller_concentration.png", width = 6, height = 5, bg = "white")

seller_scorecard %>%
  arrange(desc(revenue)) %>%
  summarise(top10pct_revenue_share = sum(head(revenue, ceiling(n() * 0.10)), na.rm = TRUE) /
              sum(revenue, na.rm = TRUE),
            sellers_with_30_orders = sum(enough_data))


# ---- E2. Fulfilment -> satisfaction (order level) ---------------------------
# Concepts: conditional means, "dose-response" (does it get worse the later it
# is?), confidence intervals, association is not causation.

lateness_summary <- delivered %>%
  mutate(lateness = cut(days_late, breaks = c(-Inf, -10, -5, 0, 3, 7, 14, Inf),
                        labels = c(">10 days early", "5-10 early", "0-5 early",
                                   "1-3 late", "4-7 late", "8-14 late", ">14 late"))) %>%
  group_by(lateness) %>%
  summarise(orders     = n(),
            avg_score  = mean(review_score),
            se         = sd(review_score) / sqrt(n()),
            low_share  = mean(review_score <= 2),
            .groups = "drop")
lateness_summary

ggplot(lateness_summary, aes(lateness, avg_score)) +
  geom_col(fill = "steelblue") +
  geom_errorbar(aes(ymin = avg_score - 1.96 * se, ymax = avg_score + 1.96 * se), width = 0.2) +
  geom_text(aes(label = comma(orders)), vjust = -1.2, size = 3) +
  coord_cartesian(ylim = c(1, 5)) +
  labs(title = "Review scores collapse as soon as an order is late",
       subtitle = "Average review score with 95% confidence interval; labels show number of orders",
       x = NULL, y = "Average review score")
ggsave("figures/E2_lateness_vs_review.png", width = 8, height = 4.5, bg = "white")

# Delivery speed matters even when on time?
delivered %>%
  filter(!is_late) %>%
  mutate(speed = cut(delivery_days, c(0, 5, 10, 15, 20, 30, Inf))) %>%
  group_by(speed) %>%
  summarise(orders = n(), avg_score = mean(review_score), low_share = mean(review_score <= 2))

# Formal test (simple): difference in mean score late vs on time
t.test(review_score ~ is_late, data = delivered)


# ---- E3. Is it the seller? Handover delay vs carrier delay -------------------
# The research question is about SELLER performance. Late delivery can be the
# seller's fault (handed to the carrier after the shipping limit) or the
# carrier's. shipping_limit_date is set per seller, so this split is the
# cleanest seller-attributable measure.
# Concept: attribution / measurement validity.

seller_orders_eda <- items_full %>%
  filter(is_delivered, measurable, !is.na(review_score)) %>%
  group_by(order_id, seller_id) %>%
  summarise(late_handover = any(late_handover, na.rm = TRUE),
            is_late       = first(is_late),
            review_score  = first(review_score),
            multi_seller  = first(multi_seller),
            .groups = "drop")

handover_table <- seller_orders_eda %>%
  filter(!multi_seller, !is.na(is_late)) %>%
  mutate(handover = if_else(late_handover, "Seller handed over late", "Seller on time"),
         delivery = if_else(is_late, "Delivered late", "Delivered on time")) %>%
  group_by(handover, delivery) %>%
  summarise(orders = n(), avg_score = mean(review_score), .groups = "drop") %>%
  mutate(share_of_orders = orders / sum(orders))
handover_table

# Of the late deliveries, how many started with a late seller handover?
seller_orders_eda %>%
  filter(!multi_seller, is_late) %>%
  summarise(late_orders = n(), share_with_late_handover = mean(late_handover))

ggplot(handover_table, aes(delivery, handover, fill = avg_score)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = paste0(round(avg_score, 2), "\n(", comma(orders), " orders)")), size = 3.5) +
  scale_fill_gradient(low = "firebrick", high = "steelblue", limits = c(1, 5)) +
  labs(title = "Average review by seller handover and final delivery",
       x = NULL, y = NULL, fill = "Avg score")
ggsave("figures/E3_handover_vs_delivery.png", width = 7, height = 4, bg = "white")


# ---- E4. Fulfilment -> satisfaction (seller level) --------------------------
# Concepts: unit of analysis (orders vs sellers), correlation (Pearson vs
# Spearman), why we need a minimum number of orders (noise in small samples).

# Main seller-side measure: share of orders handed to the carrier after the
# seller's own deadline (shipping_limit_date)
ggplot(sellers30, aes(late_handover_rate, avg_review_score)) +
  geom_point(aes(size = n_orders), alpha = 0.4, colour = "steelblue") +
  geom_smooth(method = "lm", se = TRUE, colour = "firebrick") +
  scale_x_continuous(labels = percent) +
  labs(title = "Sellers who miss their handover deadline more often get lower reviews",
       subtitle = "Sellers with at least 30 scored orders",
       x = "Late handover rate", y = "Average review score", size = "Orders")
ggsave("figures/E4_seller_handover_vs_review.png", width = 7, height = 5, bg = "white")

# Correlation matrix of the fulfilment and outcome metrics
cor_vars <- sellers30 %>%
  select(late_delivery_rate, late_handover_rate, median_handover_days, cancel_rate,
         avg_review_score, low_review_rate, revenue)
round(cor(cor_vars, use = "pairwise.complete.obs", method = "spearman"), 2)

cor.test(sellers30$late_handover_rate, sellers30$avg_review_score, method = "spearman", exact = FALSE)

# Why a threshold? Small sellers scatter wildly (funnel shape)
seller_scorecard %>%
  filter(n_orders >= 3) %>%
  ggplot(aes(n_orders, avg_review_score)) +
  geom_point(alpha = 0.3) +
  scale_x_log10() +
  geom_vline(xintercept = 30, linetype = "dashed", colour = "firebrick") +
  labs(title = "Review averages of small sellers are noisy",
       x = "Orders (log scale)", y = "Average review score")
ggsave("figures/E4_funnel.png", width = 7, height = 4, bg = "white")


# ---- E6. Fulfilment -> revenue, and the prioritisation matrix ---------------
# Concepts: 2x2 matrix with median cut lines, impact x performance thinking.
# This is the bridge from EDA to the scorecard: high revenue + poor reviews =
# biggest risk, first in line for intervention.

rev_median    <- median(sellers30$revenue)
review_median <- median(sellers30$avg_review_score, na.rm = TRUE)

sellers30 %>%
  mutate(quadrant = case_when(
    revenue >= rev_median & avg_review_score <  review_median ~ "Fix first: high revenue, low reviews",
    revenue >= rev_median & avg_review_score >= review_median ~ "Protect: high revenue, high reviews",
    revenue <  rev_median & avg_review_score <  review_median ~ "Monitor: low revenue, low reviews",
    TRUE                                                      ~ "Grow: low revenue, high reviews")) %>%
  ggplot(aes(revenue, avg_review_score, colour = quadrant)) +
  geom_point(alpha = 0.6) +
  geom_vline(xintercept = rev_median, linetype = "dashed") +
  geom_hline(yintercept = review_median, linetype = "dashed") +
  scale_x_log10(labels = label_comma(prefix = "R$ ")) +
  labs(title = "Seller prioritisation matrix",
       subtitle = "Sellers with at least 30 orders; dashed lines are medians",
       x = "Revenue (log scale)", y = "Average review score", colour = NULL) +
  theme(legend.position = "bottom") +
  guides(colour = guide_legend(nrow = 2))
ggsave("figures/E6_prioritisation_matrix.png", width = 8, height = 6, bg = "white")

# Do larger sellers fulfil better or worse? Compare revenue quartiles
sellers30 %>%
  mutate(revenue_quartile = ntile(revenue, 4)) %>%
  group_by(revenue_quartile) %>%
  summarise(sellers = n(),
            median_revenue = median(revenue),
            late_rate      = median(late_delivery_rate, na.rm = TRUE),
            handover_late  = median(late_handover_rate, na.rm = TRUE),
            avg_review     = median(avg_review_score, na.rm = TRUE))

# Revenue at risk: revenue of sellers with poor reviews
sellers30 %>%
  summarise(revenue_low_review_sellers = sum(revenue[avg_review_score < 3.8], na.rm = TRUE),
            share_of_revenue           = revenue_low_review_sellers / sum(revenue))


# ---- E7. Context and confounders --------------------------------------------
# Concepts: confounding, Simpson's paradox, faceting, seasonality.

# 7a. Time: lateness spikes around Black Friday (Nov 2017) and early 2018
orders_full %>%
  filter(measurable) %>%
  group_by(month = as.Date(format(order_purchase_timestamp, "%Y-%m-01"))) %>%   # first day of month
  summarise(late_share = mean(is_late), avg_review = mean(review_score, na.rm = TRUE)) %>%
  pivot_longer(-month) %>%
  ggplot(aes(month, value)) +
  geom_line(colour = "steelblue", linewidth = 1) +
  facet_wrap(~ name, ncol = 1, scales = "free_y",
             labeller = as_labeller(c(avg_review = "Average review", late_share = "Late share"))) +
  labs(title = "When deliveries are late, reviews drop in the same month", x = NULL, y = NULL)
ggsave("figures/E7_time_trend.png", width = 8, height = 5, bg = "white")

# 7b. Multi-seller orders: reviews are per order, so in these orders we cannot
# tell which seller the customer was rating
orders_full %>%
  filter(measurable) %>%
  group_by(multi_seller) %>%
  summarise(orders = n(), avg_review = mean(review_score, na.rm = TRUE),
            late_share = mean(is_late))


# ---- E8. A simple model that controls for confounders -----------------------
# Concepts: logistic regression, odds ratios, controlling for other factors.
# Outcome: low review (1-2 stars). Main explanatory variables: fulfilment.

model_df <- items_full %>%
  filter(is_delivered, measurable, !multi_seller, !is.na(review_score)) %>%
  group_by(order_id) %>%
  summarise(low_review    = first(review_score) <= 2,
            is_late       = first(is_late),
            late_handover = any(late_handover, na.rm = TRUE),
            delivery_days = first(delivery_days),
            n_items       = n(),
            order_value   = sum(price),
            .groups = "drop")

low_review_model <- glm(low_review ~ is_late + late_handover + delivery_days +
                          n_items + log(order_value),
                        data = model_df, family = binomial)
summary(low_review_model)

# Odds ratios are easier to explain to a manager than log-odds
exp(coef(low_review_model))[c("is_lateTRUE", "late_handoverTRUE", "delivery_days",
                              "n_items")]


# ---- E9. Robustness of the scorecard ----------------------------------------
# Concept: sensitivity analysis. Does the priority list change a lot if we pick
# a different minimum order threshold?
map_dfr(c(10, 20, 30, 50, 100), function(k) {
  s <- seller_scorecard %>% filter(n_orders >= k)
  flagged_sellers <- s %>% filter(revenue >= median(revenue),
                                  late_handover_rate > 0.10 | avg_review_score < 3.8)
  tibble(min_orders = k, sellers = nrow(s), flagged = nrow(flagged_sellers),
         flagged_revenue_share = sum(flagged_sellers$revenue) /
           sum(seller_scorecard$revenue, na.rm = TRUE))
})


# ---- E10. Export summaries for Tableau --------------------------------------
dir.create("tableau", showWarnings = FALSE)
write_csv(lateness_summary, "tableau/lateness_summary.csv")
write_csv(seller_scorecard, "tableau/seller_scorecard.csv")
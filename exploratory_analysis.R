# =============================================================================
# Olist final project: EXPLORATORY DATA ANALYSIS
#
# Research question: To what extent is seller fulfilment performance associated
# with customer satisfaction at Olist? How can a seller scorecard help managers
# identify and prioritise sellers who need intervention?
#
# Run Final_Data_Cleaning_V3.R first in the project directory. This script reads its three outputs from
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
library(scales)
out <- "section4_results"
dir.create(out, showWarnings = FALSE)
report <- function(x, name) {
  cat("\n", name, "\n")
  print(x, n = Inf, width = Inf)
  write_csv(x, file.path(out, paste0(name, ".csv")))
}
orders_full <- read_csv("clean_data/orders_full.csv")
items_full <- read_csv("clean_data/items_full.csv")
seller_scorecard <- read_csv("clean_data/seller_scorecard.csv")

theme_set(theme_minimal(base_size = 12))
dir.create("figures", showWarnings = FALSE)

# Analysis sets used throughout
delivered <- orders_full %>% filter(measurable, !is.na(review_score))   # orders with valid dates + review
sellers30 <- seller_scorecard %>% filter(enough_data)                    # sellers with >= 30 scored orders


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
  labs(title = "Review distribution for rated deliveries with valid dates",
       x = "Review score", y = "Share of rated deliveries with valid dates")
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


# ---- E3. Handover and satisfaction ------------------------------------------
# Step 6 of preparation expects each single-seller order one deadline.
# Check agreement before collapsing repeated items. Keep orders without items
# in the purchase totals, even though no seller can be assigned.
handover <- items_full %>%
  filter(!multi_seller) %>%
  distinct(order_id, seller_id, late_handover)
stopifnot(!anyDuplicated(orders_full$order_id), !anyDuplicated(handover$order_id),
          !anyDuplicated(seller_scorecard$seller_id))

orders <- orders_full %>%
  left_join(handover, by = "order_id") %>%
  mutate(scored = seller_measurable & !multi_seller & !is.na(late_handover),
         delivered_single = is_delivered & !multi_seller & !is.na(seller_id),
         rated = delivered_single & !is.na(review_score),
         matched = scored & rated)

# Reconcile both denominators with the exported scorecard before comparing them.
check <- orders %>%
  filter(!is.na(seller_id)) %>%
  group_by(seller_id) %>%
  summarise(scored_n = sum(scored), rated_n = sum(rated),
            late_n = sum(late_handover[scored]), stars = sum(review_score[rated]),
            low_n = sum(low_review[rated]), .groups = "drop") %>%
  right_join(seller_scorecard, by = "seller_id") %>%
  # Sellers with only multi-seller orders have no attributable observations.
  mutate(across(c(scored_n, rated_n, late_n, stars, low_n), ~ coalesce(.x, 0)))
stopifnot(nrow(check) == nrow(seller_scorecard),
          all(check$scored_n == check$n_scored_orders),
          all(seller_scorecard$enough_data == (seller_scorecard$n_scored_orders >= 30)),
          all(near(check$late_n, check$late_handover_rate * check$scored_n) | check$scored_n == 0),
          all(near(check$stars, check$avg_review_score * check$rated_n) | check$rated_n == 0),
          all(near(check$low_n, check$low_review_rate * check$rated_n) | check$rated_n == 0))

# 4.2 Distribution of seller activity and fulfillment performance ---------------
# Seller-order counts can include the same multi-seller purchase more than once.
# Scored orders are attributable to exactly one seller.
report(seller_scorecard %>% group_by(enough_data) %>%
         summarise(seller_count = n(), seller_orders = sum(n_orders), scored = sum(n_scored_orders),
                   zero_scored = sum(n_scored_orders == 0), .groups = "drop") %>%
         mutate(scored_share = scored / sum(scored)), "4_2_coverage")

distribution <- function(x, measure) {
  tibble(measure = measure, observed = sum(!is.na(x)), missing = sum(is.na(x)),
         minimum = min(x, na.rm = TRUE), q25 = quantile(x, .25, na.rm = TRUE),
         median = median(x, na.rm = TRUE), q75 = quantile(x, .75, na.rm = TRUE),
         maximum = max(x, na.rm = TRUE))
}
report(bind_rows(
  distribution(seller_scorecard$n_orders, "All sellers - orders"),
  distribution(seller_scorecard$n_scored_orders, "All sellers - scored orders"),
  distribution(sellers30$late_handover_rate, "Eligible - late handover rate"),
  distribution(sellers30$median_handover_days, "Eligible - median days to handover"),
  distribution(sellers30$avg_review_score, "Eligible - mean rating"),
  distribution(sellers30$low_review_rate, "Eligible - low review rate")
), "4_2_distributions")
report(orders %>% filter(scored) %>%
         summarise(scored_orders = n(), late = sum(late_handover), late_rate = mean(late_handover),
                   median_days = median(handover_days)), "4_2_handovers")

# 4.3 Customer satisfaction patterns -------------------------------------------
# A missing deadline does not invalidate a rating. Missing reviews stay missing.
report(orders %>% filter(delivered_single) %>%
         summarise(delivered_orders = n(), missing_reviews = sum(!rated), reviews = sum(rated),
                   without_scored_handover = sum(rated & !scored),
                   mean_rating = mean(review_score[rated]), median_rating = median(review_score[rated]),
                   low_reviews = sum(low_review[rated]), low_rate = mean(low_review[rated])),
       "4_3_satisfaction")
ratings <- orders %>% filter(rated) %>% count(review_score) %>% mutate(share = n / sum(n))
report(ratings, "4_3_ratings")
# 4.4 Fulfillment performance and customer satisfaction ------------------------
# Only orders with both measures enter this comparison. Check review availability
# separately, since differences in response rates could affect the comparison.
report(orders %>% filter(delivered_single, scored) %>% group_by(late_handover) %>%
         summarise(delivered_orders = n(), missing_reviews = sum(!rated),
                   review_coverage = mean(rated), .groups = "drop"), "4_4_response")
pairs <- orders %>% filter(matched)
outcomes <- function(x) {
  x %>% summarise(reviews = n(), low_reviews = sum(low_review), low_rate = mean(low_review),
                  mean_rating = mean(review_score), .groups = "drop")
}
report(pairs %>% group_by(late_handover) %>% outcomes(), "4_4_handover")
# Delivery is downstream of handover. Stratification describes context only.
cells <- pairs %>%
  mutate(delivery = case_when(is.na(is_late) ~ "Unknown", is_late ~ "Late", TRUE ~ "On time"),
         handover = if_else(late_handover, "Late", "On time")) %>%
  group_by(delivery, handover) %>% outcomes()
report(cells, "4_4_delivery_context")

seller_orders_eda <- pairs %>% filter(measurable)
stopifnot(!anyNA(seller_orders_eda$late_handover), !anyDuplicated(seller_orders_eda$order_id))

handover_table <- seller_orders_eda %>%
  filter(!is.na(is_late)) %>%
  mutate(handover = if_else(late_handover, "Seller handed over late", "Seller on time"),
         delivery = if_else(is_late, "Delivered late", "Delivered on time")) %>%
  group_by(handover, delivery) %>%
  summarise(orders = n(), avg_score = mean(review_score), .groups = "drop") %>%
  mutate(share_of_orders = orders / sum(orders))
handover_table

# Of the late deliveries, how many started with a late seller handover?
seller_orders_eda %>%
  filter(is_late) %>%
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
  geom_point(aes(size = n_scored_orders), alpha = 0.4, colour = "steelblue") +
  geom_smooth(method = "lm", se = TRUE, colour = "firebrick") +
  scale_x_continuous(labels = percent) +
  labs(title = "Sellers who miss their handover deadline more often get lower reviews",
       subtitle = "Sellers with at least 30 scored orders",
       x = "Late handover rate", y = "Average review score", size = "Scored orders")
ggsave("figures/E4_seller_handover_vs_review.png", width = 7, height = 5, bg = "white")

# Correlation matrix of the fulfilment and outcome metrics
cor_vars <- sellers30 %>%
  select(late_delivery_rate, late_handover_rate, median_handover_days, cancel_rate,
         avg_review_score, low_review_rate, revenue)
round(cor(cor_vars, use = "pairwise.complete.obs", method = "spearman"), 2)

cor.test(sellers30$late_handover_rate, sellers30$avg_review_score, method = "spearman", exact = FALSE)

# Why a threshold? Small sellers scatter wildly (funnel shape)
seller_scorecard %>%
  filter(n_scored_orders >= 3, !is.na(avg_review_score)) %>%
  ggplot(aes(n_scored_orders, avg_review_score)) +
  geom_point(alpha = 0.3) +
  scale_x_log10() +
  geom_vline(xintercept = 30, linetype = "dashed", colour = "firebrick") +
  labs(title = "Review averages of small sellers are noisy",
       x = "Scored orders (log scale)", y = "Average review score")
ggsave("figures/E4_funnel.png", width = 7, height = 4, bg = "white")


# ---- E6. Peer benchmarks and intervention priority --------------------------
# 4.5 Seller-level association and benchmarking --------------------------------
# Each eligible seller has equal weight here. Spearman's rho describes rank
# association. A seller-level correlation cannot establish an order-level effect.
association <- function(x) {
  x %>% summarise(seller_count = n(), with_reviews = sum(!is.na(avg_review_score)),
                  rho_rating = cor(late_handover_rate, avg_review_score,
                                   method = "spearman", use = "complete.obs"),
                  rho_low = cor(late_handover_rate, low_review_rate,
                                method = "spearman", use = "complete.obs"))
}
report(association(sellers30), "4_5_association")
bench <- sellers30 %>%
  summarise(median_late = median(late_handover_rate),
            median_rating = median(avg_review_score, na.rm = TRUE),
            median_sales_brl = median(revenue), priority_sellers = sum(priority_flag))
report(bench, "4_5_benchmarks")
# Median comparisons and the provisional intervention rule answer different questions.
report(sellers30 %>% group_by(above_median_lateness = late_handover_vs_median > 0,
                            below_median_rating = review_vs_median < 0) %>%
         summarise(seller_count = n(), scored_orders = sum(n_scored_orders),
                   priority_sellers = sum(priority_flag), .groups = "drop"), "4_5_peers")

ggplot(arrange(sellers30, priority_flag), aes(late_handover_rate, avg_review_score)) +
  geom_vline(xintercept = bench$median_late, linetype = 2) +
  geom_hline(yintercept = bench$median_rating, linetype = 2) +
  geom_point(aes(colour = priority_flag), alpha = .7, size = 2) +
  scale_colour_manual(values = c("FALSE" = "#215875", "TRUE" = "#B54820"),
                      labels = c("Other", "Flagged")) +
  scale_x_continuous(labels = percent) +
  labs(title = "Seller handover performance and mean rating",
       subtitle = "At least 30 scored orders per seller. Dashed lines mark seller medians.",
       x = "Late handover rate", y = "Mean rating", colour = "V3 priority") +
  theme(legend.position = "bottom")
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

basket <- items_full %>%
  group_by(order_id) %>%
  summarise(n_items = n(), order_value = sum(price), .groups = "drop")
model_df <- seller_orders_eda %>% inner_join(basket, by = "order_id")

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
# 4.6 Sensitivity analysis and robustness --------------------------------------
# Recalculate the sales benchmark at each volume threshold, keeping the same
# performance cutoffs. The 30-order case must reproduce the preparation flags.
threshold_check <- function(k) {
  x <- seller_scorecard %>% filter(n_scored_orders >= k)
  cutoff <- median(x$revenue)
  flag <- x$revenue >= cutoff &
    (x$late_handover_rate > .10 | coalesce(x$avg_review_score < 3.8, FALSE))
  if (k == 30) stopifnot(all(flag == x$priority_flag))
  association(x) %>% mutate(min_scored = k, median_sales_brl = cutoff,
                            flagged = sum(flag), flagged_share = mean(flag),
                            flagged_revenue_share = sum(x$revenue[flag]) / sum(seller_scorecard$revenue, na.rm = TRUE))
}
report(bind_rows(lapply(c(10, 20, 30, 50, 100), threshold_check)), "4_6_thresholds")

# A review answered before receipt may reflect a different experience.
# Also check whether the gap persists if only one-star reviews count as low.
review_gap <- function(x, sample_name, max_score = 2) {
  low <- x$review_score <= max_score
  late <- x$late_handover
  tibble(sample = sample_name, low_up_to = max_score, on_time_n = sum(!late), late_n = sum(late),
         on_time_rate = mean(low[!late]), late_rate = mean(low[late]),
         gap_pp = 100 * (late_rate - on_time_rate))
}
report(bind_rows(
  review_gap(pairs, "All matched"),
  review_gap(filter(pairs, measurable, review_answer_timestamp >= order_delivered_customer_date),
             "Answered at or after delivery"),
  review_gap(pairs, "All matched", 1)
), "4_6_review_gap")

# Compare orders within eligible sellers with at least five in each group.
# This holds seller identity fixed, but basket mix and other factors may differ.
within_seller <- pairs %>%
  semi_join(sellers30, by = "seller_id") %>%
  group_by(seller_id) %>%
  filter(sum(late_handover) >= 5, sum(!late_handover) >= 5) %>%
  summarise(gap_pp = 100 * (mean(low_review[late_handover]) - mean(low_review[!late_handover])),
            .groups = "drop")
report(within_seller %>% summarise(seller_count = n(), positive_gaps = sum(gap_pp > 0),
                                   median_gap_pp = median(gap_pp)), "4_6_within_seller")


# ---- E10. Export summaries for Tableau --------------------------------------
dir.create("tableau", showWarnings = FALSE)
write_csv(lateness_summary, "tableau/lateness_summary.csv")
write_csv(seller_scorecard, "tableau/seller_scorecard.csv")
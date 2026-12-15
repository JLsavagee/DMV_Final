# Olist | Section 4. Exploratory data analysis
# Run after Final_Data_Cleaning_V3.R, from the folder containing clean_data/
# Rscript Olist_Section_4_EDA.R [clean_data] [section4_results]
# Only aggregate tables and unlabelled charts are written to disk.
library(dplyr)
library(readr)
library(ggplot2)

args <- commandArgs(trailingOnly = TRUE)
src <- if (length(args) >= 1) args[1] else "clean_data"
out <- if (length(args) >= 2) args[2] else "section4_results"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

read_clean <- function(name) {
  path <- file.path(src, paste0(name, ".csv"))
  if (!file.exists(path)) stop("Missing ", path, ". Run Final_Data_Cleaning_V3.R first.")
  x <- read_csv(path, show_col_types = FALSE)
  stopifnot(nrow(problems(x)) == 0)
  x
}
report <- function(x, name) {
  cat("\n", name, "\n")
  print(x, n = Inf, width = Inf)
  write_csv(x, file.path(out, paste0(name, ".csv")))
}
chart <- function(p, name) {
  ggsave(file.path(out, paste0(name, ".png")), p + theme_minimal(base_size = 12),
         width = 8, height = 4.8, dpi = 180, bg = "white")
}

orders <- read_clean("orders_full")
items <- read_clean("items_full")
sellers <- read_clean("seller_scorecard")

# Step 6 of preparation gives each single-seller order one deadline.
# Check agreement before collapsing repeated items. Keep orders without items
# in the purchase totals, even though no seller can be assigned.
handover <- items %>%
  filter(!multi_seller) %>%
  distinct(order_id, seller_id, late_handover)
stopifnot(!anyDuplicated(orders$order_id), !anyDuplicated(handover$order_id),
          !anyDuplicated(sellers$seller_id))

orders <- orders %>%
  left_join(handover, by = "order_id") %>%
  mutate(month = as.Date(format(order_purchase_timestamp, "%Y-%m-01", tz = "UTC")),
         scored = seller_measurable & !multi_seller & !is.na(late_handover),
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
  right_join(sellers, by = "seller_id") %>%
  # Sellers with only multi-seller orders have no attributable observations.
  mutate(across(c(scored_n, rated_n, late_n, stars, low_n), ~ coalesce(.x, 0)))
stopifnot(nrow(check) == nrow(sellers),
          all(check$scored_n == check$n_scored_orders),
          all(sellers$enough_data == (sellers$n_scored_orders >= 30)),
          all(near(check$late_n, check$late_handover_rate * check$scored_n) | check$scored_n == 0),
          all(near(check$stars, check$avg_review_score * check$rated_n) | check$rated_n == 0),
          all(near(check$low_n, check$low_review_rate * check$rated_n) | check$rated_n == 0))

# 4.1 Temporal coverage and order distribution ---------------------------------
# Group by purchase month. A later delivery or review stays with its purchase.
monthly <- orders %>%
  group_by(month) %>%
  summarise(purchases = n(), delivered = sum(is_delivered), canceled_or_unavailable = sum(is_canceled),
            scored_orders = sum(scored), rated_orders = sum(rated), matched_orders = sum(matched),
            .groups = "drop")
report(monthly, "4_1_monthly")
report(orders %>% count(order_status, name = "orders") %>% mutate(share = orders / sum(orders)),
       "4_1_status")
chart(ggplot(monthly, aes(month, purchases)) +
        geom_line(colour = "#215875") + geom_point(colour = "#215875") +
        expand_limits(y = 0) + scale_x_date(date_breaks = "3 months", date_labels = "%b %Y") +
        labs(title = "Orders by purchase month", x = NULL, y = "All orders"), "4_1_purchases")

# 4.2 Distribution of seller activity and fulfillment performance ---------------
# Seller-order counts can include the same multi-seller purchase more than once.
# Scored orders are attributable to exactly one seller.
eligible <- sellers %>% filter(enough_data)
report(sellers %>% group_by(enough_data) %>%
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
  distribution(sellers$n_orders, "All sellers - orders"),
  distribution(sellers$n_scored_orders, "All sellers - scored orders"),
  distribution(eligible$late_handover_rate, "Eligible - late handover rate"),
  distribution(eligible$median_handover_days, "Eligible - median days to handover"),
  distribution(eligible$avg_review_score, "Eligible - mean rating"),
  distribution(eligible$low_review_rate, "Eligible - low review rate")
), "4_2_distributions")
report(orders %>% filter(scored) %>%
         summarise(scored_orders = n(), late = sum(late_handover), late_rate = mean(late_handover),
                   median_days = median(handover_days)), "4_2_handovers")
chart(ggplot(sellers, aes(n_orders)) +
        geom_histogram(bins = 30, fill = "#215875", colour = "white") + scale_x_log10() +
        labs(title = "Seller activity across the marketplace",
             x = "Orders per seller (log scale)", y = "Sellers"), "4_2_activity")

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
chart(ggplot(ratings, aes(review_score, 100 * share)) +
        geom_col(fill = "#215875", width = .7) +
        labs(title = "Ratings for delivered single-seller orders",
             x = "Review score", y = "Share of reviews (%)"), "4_3_ratings")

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
chart(ggplot(filter(cells, delivery != "Unknown"), aes(delivery, 100 * low_rate, fill = handover)) +
        geom_col(position = "dodge", width = .7) +
        scale_fill_manual(values = c("On time" = "#215875", "Late" = "#B54820")) +
        labs(title = "Low ratings by handover and delivery timing",
             subtitle = "Orders with known delivery timing",
             x = "Delivery", y = "Reviews rated 1 or 2 (%)", fill = "Handover"), "4_4_low_reviews")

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
report(association(eligible), "4_5_association")
bench <- eligible %>%
  summarise(median_late = median(late_handover_rate),
            median_rating = median(avg_review_score, na.rm = TRUE),
            median_sales_brl = median(revenue), priority_sellers = sum(priority_flag))
report(bench, "4_5_benchmarks")
# Median comparisons and the provisional intervention rule answer different questions.
report(eligible %>% group_by(above_median_lateness = late_handover_vs_median > 0,
                            below_median_rating = review_vs_median < 0) %>%
         summarise(seller_count = n(), scored_orders = sum(n_scored_orders),
                   priority_sellers = sum(priority_flag), .groups = "drop"), "4_5_peers")
chart(ggplot(eligible, aes(100 * late_handover_rate, avg_review_score)) +
        geom_vline(xintercept = 100 * bench$median_late, linetype = 2) +
        geom_hline(yintercept = bench$median_rating, linetype = 2) +
        geom_point(aes(colour = priority_flag), alpha = .65, size = 2) +
        scale_colour_manual(values = c("FALSE" = "#215875", "TRUE" = "#B54820"),
                            labels = c("Other", "Flagged")) +
        labs(title = "Seller handover performance and mean rating",
             subtitle = "At least 30 scored orders per seller. Dashed lines mark seller medians.",
             x = "Late handovers (%)", y = "Mean rating", colour = "Priority rule"),
      "4_5_sellers")

# 4.6 Sensitivity analysis and robustness --------------------------------------
# Recalculate the sales benchmark at each volume threshold, keeping the same
# performance cutoffs. The 30-order case must reproduce the preparation flags.
threshold_check <- function(k) {
  x <- sellers %>% filter(n_scored_orders >= k)
  cutoff <- median(x$revenue)
  flag <- x$revenue >= cutoff &
    (x$late_handover_rate > .10 | coalesce(x$avg_review_score < 3.8, FALSE))
  if (k == 30) stopifnot(all(flag == x$priority_flag))
  association(x) %>% mutate(min_scored = k, median_sales_brl = cutoff,
                            flagged = sum(flag), flagged_share = mean(flag))
}
report(bind_rows(lapply(c(20, 30, 50), threshold_check)), "4_6_thresholds")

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
  semi_join(eligible, by = "seller_id") %>%
  group_by(seller_id) %>%
  filter(sum(late_handover) >= 5, sum(!late_handover) >= 5) %>%
  summarise(gap_pp = 100 * (mean(low_review[late_handover]) - mean(low_review[!late_handover])),
            .groups = "drop")
report(within_seller %>% summarise(seller_count = n(), positive_gaps = sum(gap_pp > 0),
                                   median_gap_pp = median(gap_pp)), "4_6_within_seller")

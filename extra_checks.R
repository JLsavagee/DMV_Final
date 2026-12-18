# =============================================================================
# Olist final project: EXTRA CHECKS
#
# Run Final_Data_Cleaning_V3.R first. This script reads its outputs from
# clean_data/ and prints the numbers in the report that the other two scripts
# do not print:
#   C1  Mean rating vs share of low ratings (Section 2.1)
#   C2  Priority list size under other cutoffs (Section 5.2)
#   C3  Canceled orders that reached a carrier (Section 7.2)
#   C4  Seller codes used in the dashboard and the report
# =============================================================================

library(dplyr)
library(readr)

orders_full <- read_csv("clean_data/orders_full.csv", show_col_types = FALSE)
seller_scorecard <- read_csv("clean_data/seller_scorecard.csv", show_col_types = FALSE)

# ---- C1. Mean rating vs share of low ratings (Section 2.1) -------------------
sellers30 <- seller_scorecard %>% filter(enough_data)
cat("C1 Spearman, mean rating vs low-rating share, 618 sellers:",
    round(cor(sellers30$avg_review_score, sellers30$low_review_rate, method = "spearman"), 2), "\n")
top <- sellers30 %>% filter(avg_review_score >= 4.5)
cat("   among sellers with a mean of 4.5 or more:",
    round(cor(top$avg_review_score, top$low_review_rate, method = "spearman"), 2), "\n")

# ---- C2. Priority list size under other cutoffs (Section 5.2) ----------------
sales_min <- median(sellers30$revenue)
list_size <- function(late_cut, rating_cut, sales = TRUE) {
  x <- sellers30
  if (sales) x <- x %>% filter(revenue >= sales_min)
  sum(x$late_handover_rate > late_cut | coalesce(x$avg_review_score < rating_cut, FALSE))
}
print(tibble(
  rule = c("Default (10%, 3.8)", "Late cutoff 15%", "Rating cutoff 4.0",
           "Both seller medians", "Default without sales minimum"),
  sellers = c(list_size(.10, 3.8), list_size(.15, 3.8), list_size(.10, 4.0),
              list_size(median(sellers30$late_handover_rate), median(sellers30$avg_review_score)),
              list_size(.10, 3.8, sales = FALSE))))
cat("   sales minimum (median of eligible sellers): R$", round(sales_min, 2), "\n")

# ---- C3. Canceled orders that reached a carrier (Section 7.2) ----------------
print(orders_full %>% filter(order_status == "canceled") %>%
        summarise(canceled = n(), reached_carrier = sum(!is.na(order_delivered_carrier_date))))

# ---- C4. Seller codes ----------------------------------------------------------
# Codes follow the alphabetical order of the original seller IDs.
codes <- seller_scorecard %>% arrange(seller_id) %>%
  mutate(seller_code = sprintf("S%04d", row_number()))
print(codes %>% filter(n_scored_orders == 970) %>% select(seller_code, n_scored_orders, late_handover_rate))

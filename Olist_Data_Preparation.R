# =============================================================================
# Olist final project: DATA CLEANING AND PREPARATION
#
# Research question: To what extent is seller fulfillment performance associated
# with customer satisfaction, revenue and repeat purchasing at Olist? How can a
# seller scorecard help managers identify and prioritise sellers who need
# intervention?
#
# Datasets (7 of 9, see Table 1 in the report):
#   order items (central fact table), orders, order reviews, sellers, customers,
#   products, product category translation.
# Not used: payments (recorded per order, cannot be split between sellers in
#   multi-seller orders; revenue comes from item prices instead) and
#   geolocation (zip prefix is not unique; seller/customer state is enough).
#
# Output tables:
#   orders_full      1 row per order   (orders + customers + one review)
#   items_full       1 row per item    (order items + orders + sellers + products)
#   seller_scorecard 1 row per seller  (tiles: fulfillment, reviews, reorder, revenue)
# =============================================================================

library(tidyverse)   # dplyr, readr, stringr, tidyr, ggplot2, lubridate (>= 2.0)
library(lubridate)
setwd("/Users/helgeharris/Desktop/DMAV FINAL PROJECT")

customers   <- read_csv("olist_customers_dataset.csv")
order_items <- read_csv("olist_order_items_dataset.csv")
reviews     <- read_csv("olist_order_reviews_dataset.csv")
orders      <- read_csv("olist_orders_dataset.csv")
sellers     <- read_csv("olist_sellers_dataset.csv")
products    <- read_csv("olist_products_dataset.csv")
translation <- read_csv("product_category_name_translation.csv")

# Raw row counts (these are the numbers in Table 1 of the report)
raw_counts <- tibble(
  table = c("order_items", "orders", "reviews", "sellers", "customers",
            "products", "translation"),
  rows  = c(nrow(order_items), nrow(orders), nrow(reviews), nrow(sellers),
            nrow(customers), nrow(products), nrow(translation)))
raw_counts

stopifnot(raw_counts$rows == c(112650, 99441, 99224, 3095, 99441, 32951, 71))


# ---- STEP 1: Verify the ER model (Figure 1) ---------------------------------
# Each check reproduces a figure stated in the "Data and Data Model" section.
# If a stopifnot() fails, the data differ from what the report says.

# Primary keys: should all be 0 duplicates
orders      %>% count(order_id)                %>% filter(n > 1) %>% nrow()  # PK orders
customers   %>% count(customer_id)             %>% filter(n > 1) %>% nrow()  # PK customers
sellers     %>% count(seller_id)               %>% filter(n > 1) %>% nrow()  # PK sellers
products    %>% count(product_id)              %>% filter(n > 1) %>% nrow()  # PK products
translation %>% count(product_category_name)   %>% filter(n > 1) %>% nrow()  # PK translation
order_items %>% count(order_id, order_item_id) %>% filter(n > 1) %>% nrow()  # composite PK
reviews     %>% count(review_id, order_id)     %>% filter(n > 1) %>% nrow()  # composite PK

# Customers -> orders: one-to-one on customer_id; the person is customer_unique_id
customers %>% summarise(records = n(), unique_customers = n_distinct(customer_unique_id))
stopifnot(n_distinct(customers$customer_unique_id) == 96096)

# Orders -> order items: one to zero or many (max 21 items, 775 orders without items)
items_per_order <- order_items %>% count(order_id, name = "n_items")
max(items_per_order$n_items)
anti_join(orders, order_items, by = "order_id") %>% count(order_status)
stopifnot(nrow(anti_join(orders, order_items, by = "order_id")) == 775)

# Sellers -> order items: every seller sold at least once; 1,278 multi-seller orders
stopifnot(nrow(anti_join(sellers, order_items, by = "seller_id")) == 0)
multi_seller_orders <- order_items %>%
  group_by(order_id) %>%
  summarise(n_sellers = n_distinct(seller_id), .groups = "drop") %>%
  filter(n_sellers > 1)
nrow(multi_seller_orders)
stopifnot(nrow(multi_seller_orders) == 1278)

# Products -> order items: every product sold at least once
stopifnot(nrow(anti_join(products, order_items, by = "product_id")) == 0)

# Orders -> reviews: one to zero or many (547 orders with >1 review, 768 with none,
# 814 repeated review_ids)
reviews %>% count(order_id)  %>% filter(n > 1) %>% nrow()
reviews %>% count(review_id) %>% filter(n > 1) %>% nrow()
anti_join(orders, reviews, by = "order_id") %>% nrow()

# Do the duplicate reviews disagree on the score?
reviews %>%
  group_by(order_id) %>%
  filter(n() > 1) %>%
  summarise(different_scores = n_distinct(review_score) > 1) %>%
  count(different_scores)

# Translation -> products: 610 products without category, 2 untranslated categories
sum(is.na(products$product_category_name))
products %>%
  distinct(product_category_name) %>%
  filter(!is.na(product_category_name)) %>%
  anti_join(translation, by = "product_category_name")

# Referential integrity: every foreign key must match a parent key (expect 0)
stopifnot(
  nrow(anti_join(order_items, orders,    by = "order_id"))    == 0,
  nrow(anti_join(order_items, sellers,   by = "seller_id"))   == 0,
  nrow(anti_join(order_items, products,  by = "product_id"))  == 0,
  nrow(anti_join(orders,      customers, by = "customer_id")) == 0,
  nrow(anti_join(reviews,     orders,    by = "order_id"))    == 0
)


# ---- STEP 2: Clean individual tables and fix data types ---------------------
# read_csv already parses the timestamps as date-times. as_datetime() makes
# that explicit without re-parsing. Do NOT use ymd_hms() here: on columns that
# are already date-times it converts to text first, and every value at exactly
# midnight (all estimated delivery dates!) fails to parse and becomes NA.
orders <- orders %>%
  mutate(across(c(order_purchase_timestamp, order_approved_at,
                  order_delivered_carrier_date, order_delivered_customer_date,
                  order_estimated_delivery_date), as_datetime),
         order_status = factor(order_status))

order_items <- order_items %>%
  mutate(shipping_limit_date = as_datetime(shipping_limit_date))

# Zip code prefixes are labels, not numbers (keep leading zeros)
customers <- customers %>%
  mutate(customer_zip_code_prefix = str_pad(customer_zip_code_prefix, 5, pad = "0"))
sellers <- sellers %>%
  mutate(seller_zip_code_prefix = str_pad(seller_zip_code_prefix, 5, pad = "0"))

# Reviews: reduce to one review per order (the intended 1:1 design).
# Keep the most recently answered review, since it reflects the final verdict.
reviews_clean <- reviews %>%
  arrange(order_id, desc(review_answer_timestamp)) %>%
  distinct(order_id, .keep_all = TRUE) %>%
  mutate(review_score = as.integer(review_score),
         has_comment  = !is.na(review_comment_message)) %>%
  select(order_id, review_id, review_score, has_comment,
         review_creation_date, review_answer_timestamp)

nrow(reviews) - nrow(reviews_clean)   # reviews removed by deduplication
stopifnot(n_distinct(reviews_clean$order_id) == nrow(reviews_clean))

# Products: add English category names (for readable labels and peer benchmarking).
# The two categories missing from the translation table are translated by hand,
# and products without a category get the label "unknown".
translation_full <- translation %>%
  bind_rows(tibble(
    product_category_name         = c("pc_gamer",
                                      "portateis_cozinha_e_preparadores_de_alimentos"),
    product_category_name_english = c("pc_gamer",
                                      "portable_kitchen_and_food_preparers")))

products_clean <- products %>%
  left_join(translation_full, by = "product_category_name") %>%
  mutate(category = coalesce(product_category_name_english, "unknown")) %>%
  select(product_id, category, product_photos_qty, product_weight_g)

products_clean %>% count(category == "unknown")   # expect 610
stopifnot(nrow(products_clean) == nrow(products))


# ---- STEP 3: Filter the scope -----------------------------------------------
# The raw data run from Sep 2016 to Oct 2018, but there are very few orders
# before Jan 2017 and after Aug 2018, so we restrict to Jan 2017 - Aug 2018.
orders %>% count(month = floor_date(order_purchase_timestamp, "month")) %>% print(n = Inf)

orders_scoped <- orders %>%
  filter(order_purchase_timestamp >= ymd("2017-01-01"),
         order_purchase_timestamp <  ymd("2018-09-01")) %>%
  mutate(is_delivered = order_status == "delivered",
         is_canceled  = order_status %in% c("canceled", "unavailable"))

orders_scoped %>% count(order_status, sort = TRUE)
nrow(orders) - nrow(orders_scoped)   # orders removed by the date filter

# We KEEP canceled orders here so we can compute each seller's cancellation
# rate. Delivery and review metrics later use delivered orders only.
# Orders with no items (Step 1) cannot be linked to a seller, so they drop out
# of items_full and the scorecard automatically.


# ---- STEP 4: Missing values and outliers ------------------------------------
colSums(is.na(orders_scoped))
colSums(is.na(order_items))
colSums(is.na(reviews_clean))

# Delivered orders that are missing a delivery date can't be measured
orders_scoped %>% filter(is_delivered, is.na(order_delivered_customer_date)) %>% nrow()

# Impossible date sequences
orders_scoped %>%
  summarise(carrier_before_purchase  = sum(order_delivered_carrier_date < order_purchase_timestamp, na.rm = TRUE),
            delivered_before_carrier = sum(order_delivered_customer_date < order_delivered_carrier_date, na.rm = TRUE))

orders_scoped <- orders_scoped %>%
  mutate(date_problem = (is_delivered & is.na(order_delivered_customer_date)) |
                        coalesce(order_delivered_carrier_date < order_purchase_timestamp, FALSE) |
                        coalesce(order_delivered_customer_date < order_delivered_carrier_date, FALSE))

orders_scoped %>% count(date_problem)
# Decision: we flag these instead of deleting them, and exclude them from
# delivery-time metrics. Document this in the report.

# Price and freight outliers: inspect before deciding anything
summary(order_items$price)
summary(order_items$freight_value)
order_items %>% filter(freight_value == 0) %>% nrow()   # free shipping?

ggplot(order_items, aes(price)) +
  geom_histogram(bins = 60, fill = "steelblue") +
  scale_x_log10() +
  labs(title = "Item price distribution (log scale)", x = "Price (BRL)", y = "Items") +
  theme_minimal()
# High prices are plausible (furniture, electronics), so we keep them but use
# medians alongside means in the scorecard.


# ---- STEP 5: Combine the tables (following Figure 1) ------------------------
# 5a. orders_full: one row per order (orders + customers + one review)
orders_full <- orders_scoped %>%
  left_join(customers,     by = "customer_id") %>%
  left_join(reviews_clean, by = "order_id") %>%
  mutate(multi_seller = order_id %in% multi_seller_orders$order_id)

stopifnot(nrow(orders_full) == nrow(orders_scoped))   # join must not add rows

# 5b. items_full: one row per item, built around the central fact table
#     order items -> orders (+ customers, reviews) -> sellers -> products
items_full <- order_items %>%
  inner_join(orders_full %>%
               select(order_id, customer_unique_id, customer_state,
                      order_status, is_delivered, is_canceled, date_problem,
                      multi_seller, order_purchase_timestamp,
                      order_delivered_carrier_date, order_delivered_customer_date,
                      order_estimated_delivery_date, review_score),
             by = "order_id") %>%                       # inner join applies the date filter
  left_join(sellers,        by = "seller_id") %>%
  left_join(products_clean, by = "product_id")

stopifnot(nrow(items_full) == nrow(order_items %>% semi_join(orders_scoped, by = "order_id")))


# ---- STEP 6: Build order-level fields ---------------------------------------
# 6a. Repeat purchasing: did this person (customer_unique_id) order again later?
orders_full <- orders_full %>%
  group_by(customer_unique_id) %>%
  arrange(order_purchase_timestamp, .by_group = TRUE) %>%
  mutate(customer_order_number = row_number(),
         customer_total_orders = n(),
         ordered_again_later   = customer_order_number < customer_total_orders) %>%
  ungroup()

orders_full %>% summarise(share_repeat_customers = mean(customer_total_orders > 1))

# Right-censoring: an order placed in Aug 2018 has almost no time to be followed
# by another order. We only count repeat behaviour for orders with at least
# 180 days of follow-up inside the data window.
end_of_window   <- ymd("2018-09-01")
followup_days   <- 180
orders_full <- orders_full %>%
  mutate(repeat_observable = order_purchase_timestamp <= end_of_window - days(followup_days))

# 6b. Fulfillment fields (only meaningful for delivered orders without date problems)
orders_full <- orders_full %>%
  mutate(
    measurable     = is_delivered & !date_problem,
    handover_days  = if_else(measurable,                       # purchase -> carrier
                             as.numeric(difftime(order_delivered_carrier_date,
                                                 order_purchase_timestamp, units = "days")),
                             NA_real_),
    delivery_days  = if_else(measurable,                       # purchase -> customer
                             as.numeric(difftime(order_delivered_customer_date,
                                                 order_purchase_timestamp, units = "days")),
                             NA_real_),
    days_late      = if_else(measurable,                       # vs promised date
                             as.numeric(as_date(order_delivered_customer_date) -
                                        as_date(order_estimated_delivery_date)),
                             NA_real_),
    is_late        = days_late > 0,
    low_review     = review_score <= 2
  )

summary(orders_full %>% select(handover_days, delivery_days, days_late))

# 6c. Item-level seller fields.
# shipping_limit_date is set per item (per seller), so the handover deadline
# check is the most seller-specific fulfillment measure we have.
# Note: the carrier and delivery dates are recorded per ORDER. In the 1,278
# multi-seller orders they cannot be split between sellers; see Step 7.
items_full <- items_full %>%
  left_join(orders_full %>% select(order_id, handover_days, delivery_days,
                                   days_late, is_late, ordered_again_later,
                                   repeat_observable),
            by = "order_id") %>%
  mutate(
    handover_days_late = as.numeric(difftime(order_delivered_carrier_date,
                                             shipping_limit_date, units = "days")),
    late_handover      = handover_days_late > 0
  )

# 6d. Did the customer come back to the SAME seller later?
items_full <- items_full %>%
  group_by(customer_unique_id, seller_id) %>%
  mutate(seller_orders_by_customer = n_distinct(order_id),
         last_order_with_seller    = max(order_purchase_timestamp),
         bought_seller_again_later = order_purchase_timestamp < last_order_with_seller) %>%
  ungroup() %>%
  select(-seller_orders_by_customer, -last_order_with_seller)

summary(items_full$handover_days_late)


# ---- STEP 7: Aggregate to the seller scorecard ------------------------------
# Revenue is the sum of item PRICES (freight is reported separately, it is a
# cost passed on to the customer, not seller revenue). Profit cannot be
# computed: the data contain no product cost or Olist commission.
#
# Review score and lateness are ORDER-level, so we first reduce to one row per
# seller x order to avoid counting an order with 3 items from the same seller
# three times.
seller_orders <- items_full %>%
  group_by(seller_id, order_id) %>%
  summarise(seller_state        = first(seller_state),
            customer_unique_id  = first(customer_unique_id),
            order_purchase_timestamp = first(order_purchase_timestamp),
            is_delivered        = first(is_delivered),
            is_canceled         = first(is_canceled),
            multi_seller        = first(multi_seller),
            review_score        = first(review_score),
            is_late             = first(is_late),
            days_late           = first(days_late),
            handover_days       = first(handover_days),
            delivery_days       = first(delivery_days),
            late_handover       = any(late_handover, na.rm = TRUE),
            ordered_again_later = first(ordered_again_later),
            bought_seller_again = first(bought_seller_again_later),
            repeat_observable   = first(repeat_observable),
            order_revenue       = sum(price),
            order_freight       = sum(freight_value),
            n_items             = n(),
            .groups = "drop")

# Seller's main category = category with the most revenue (for peer benchmarking)
seller_main_category <- items_full %>%
  group_by(seller_id, category) %>%
  summarise(cat_revenue = sum(price), .groups = "drop") %>%
  group_by(seller_id) %>%
  slice_max(cat_revenue, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(seller_id, main_category = category)

seller_scorecard <- seller_orders %>%
  group_by(seller_id, seller_state) %>%
  summarise(
    # Activity
    n_orders             = n(),
    n_customers          = n_distinct(customer_unique_id),
    multi_seller_share   = mean(multi_seller),
    first_sale           = min(order_purchase_timestamp),
    last_sale            = max(order_purchase_timestamp),
    # Fulfillment (the explanatory side of the research question)
    cancel_rate          = mean(is_canceled),
    late_handover_rate   = mean(late_handover[is_delivered]),
    median_handover_days = median(handover_days, na.rm = TRUE),
    median_delivery_days = median(delivery_days, na.rm = TRUE),
    late_delivery_rate   = mean(is_late, na.rm = TRUE),
    # Tile 1: Reviews (customer satisfaction)
    avg_review_score     = mean(review_score, na.rm = TRUE),
    low_review_rate      = mean(review_score <= 2, na.rm = TRUE),
    avg_review_single_seller = mean(review_score[!multi_seller], na.rm = TRUE),
    # Tile 2: Reorder (repeat purchasing, only orders with 180 days follow-up)
    n_orders_repeat_obs  = sum(repeat_observable),
    repeat_rate          = mean(ordered_again_later[repeat_observable]),
    seller_repeat_rate   = mean(bought_seller_again[repeat_observable]),
    # Tile 3: Revenue (item prices, delivered + in-transit, excluding canceled)
    revenue              = sum(order_revenue[!is_canceled]),
    freight_total        = sum(order_freight[!is_canceled]),
    avg_order_value      = mean(order_revenue[!is_canceled]),
    median_order_value   = median(order_revenue[!is_canceled]),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ replace(.x, is.nan(.x), NA))) %>%   # NaN (no data) -> NA
  left_join(seller_main_category, by = "seller_id")

stopifnot(nrow(seller_scorecard) == n_distinct(seller_orders$seller_id))

# Minimum order threshold: rates based on a handful of orders are unreliable
seller_scorecard %>% count(n_orders >= 30)
min_orders <- 30   # discuss and justify this choice in the report

seller_scorecard <- seller_scorecard %>%
  mutate(enough_data = n_orders >= min_orders)

# Peer benchmarks: compare each seller with sellers in the same category and
# the same state (medians over sellers with enough data)
category_bench <- seller_scorecard %>%
  filter(enough_data) %>%
  group_by(main_category) %>%
  summarise(cat_median_review = median(avg_review_score, na.rm = TRUE),
            cat_median_late   = median(late_delivery_rate, na.rm = TRUE),
            .groups = "drop")

state_bench <- seller_scorecard %>%
  filter(enough_data) %>%
  group_by(seller_state) %>%
  summarise(state_median_review = median(avg_review_score, na.rm = TRUE),
            state_median_late   = median(late_delivery_rate, na.rm = TRUE),
            .groups = "drop")

seller_scorecard <- seller_scorecard %>%
  left_join(category_bench, by = "main_category") %>%
  left_join(state_bench,    by = "seller_state") %>%
  mutate(review_vs_category = avg_review_score   - cat_median_review,
         late_vs_category   = late_delivery_rate - cat_median_late)

# A simple first priority flag (refine together with the group):
# sellers with enough orders, above-median revenue and a poor delivery or review record
seller_scorecard <- seller_scorecard %>%
  mutate(priority_flag = enough_data &
           revenue >= median(revenue[enough_data]) &
           (late_delivery_rate > 0.10 | avg_review_score < 3.8))

seller_scorecard %>% filter(priority_flag) %>% arrange(desc(revenue)) %>% head(20)


# ---- Final checks and export ------------------------------------------------
tibble(table = c("orders_full", "items_full", "seller_scorecard"),
       rows  = c(nrow(orders_full), nrow(items_full), nrow(seller_scorecard)))

dir.create("clean_data", showWarnings = FALSE)
write_csv(orders_full,      "clean_data/orders_full.csv")
write_csv(items_full,       "clean_data/items_full.csv")
write_csv(seller_scorecard, "clean_data/seller_scorecard.csv")

# =============================================================================
# Olist final project: DATA CLEANING AND PREPARATION
#
# Research question: To what extent is seller fulfilment performance associated
# with customer satisfaction at Olist? How can a seller scorecard help managers
# identify and prioritise sellers who need intervention?
#
# Focus: the SELLER leg of fulfilment, from purchase to handover to the carrier.
# The carrier leg (carrier to customer) is outside the seller's control, so it
# is kept only as context and never used to judge a seller.
#
#   purchase --> approval --> handover to carrier --> delivery to customer
#   |---------- seller leg (scored) -----------|---- carrier leg (context) --|
#   The seller's deadline is shipping_limit_date (order items table).
#
# Core tables (3 of 9):
#   order items  central fact table: item -> order and seller, price, and the
#                seller's handover deadline (shipping_limit_date)
#   orders       status and the purchase, approval, carrier handover, delivery
#                and estimated delivery timestamps
#   reviews      review score = customer satisfaction
# Auxiliary table:
#   sellers      seller city and state, attached to the finished scorecard
#                only, so the dashboard can show and filter sellers by location.
#                It plays no part in the cleaning or the measures.
# Not used: customers, products, payments, geolocation, category translation.
#
# Output tables (folder clean_data/):
#   orders_full      1 row per order   (orders + one review + order-level fields)
#   items_full       1 row per item    (order items + order fields)
#   seller_scorecard 1 row per seller  (+ seller location for the dashboard)


library(dplyr)
library(readr)
library(ggplot2)
setwd("/Users/helgeharris/Desktop/DMAV FINAL PROJECT")

order_items <- read_csv("olist_order_items_dataset.csv")
orders      <- read_csv("olist_orders_dataset.csv")
reviews     <- read_csv("olist_order_reviews_dataset.csv")
sellers     <- read_csv("olist_sellers_dataset.csv")      # auxiliary, Step 7 only

raw_counts <- tibble(table = c("order_items", "orders", "reviews", "sellers"),
                     rows  = c(nrow(order_items), nrow(orders), nrow(reviews), nrow(sellers)))
raw_counts
stopifnot(raw_counts$rows == c(112650, 99441, 99224, 3095))


# ---- STEP 1: Check keys and relationships ------------------------------------
# A join on a key that is not unique silently duplicates rows, so we test the
# keys before joining. Each line should print 0.
orders      %>% count(order_id)                %>% filter(n > 1) %>% nrow()  # PK orders
order_items %>% count(order_id, order_item_id) %>% filter(n > 1) %>% nrow()  # PK order items
reviews     %>% count(review_id, order_id)     %>% filter(n > 1) %>% nrow()  # PK reviews
sellers     %>% count(seller_id)               %>% filter(n > 1) %>% nrow()  # PK sellers

# Orders -> order items: one to zero or many
max(count(order_items, order_id)$n)                                  # max 21 items per order
anti_join(orders, order_items, by = "order_id") %>% count(order_status)
stopifnot(nrow(anti_join(orders, order_items, by = "order_id")) == 775)

# One order can contain items from several sellers. The carrier handover date
# and the review are recorded per ORDER, so in these orders we cannot tell
# which seller they belong to.
multi_seller_orders <- order_items %>%
  group_by(order_id) %>%
  summarise(n_sellers = n_distinct(seller_id), .groups = "drop") %>%
  filter(n_sellers > 1)
stopifnot(nrow(multi_seller_orders) == 1278)

# The handover deadline is the same for all items of one seller in one order
order_items %>%
  group_by(order_id, seller_id) %>%
  summarise(deadlines = n_distinct(shipping_limit_date), .groups = "drop") %>%
  count(deadlines)                                                    # all 1

# Orders -> reviews: intended one-to-one, but some orders have several reviews
reviews %>% count(order_id) %>% filter(n > 1) %>% nrow()             # 547 orders
anti_join(orders, reviews, by = "order_id") %>% nrow()               # 768 without review

# Referential integrity: every foreign key has a parent row
stopifnot(nrow(anti_join(order_items, orders,  by = "order_id"))  == 0,
          nrow(anti_join(reviews,     orders,  by = "order_id"))  == 0,
          nrow(anti_join(order_items, sellers, by = "seller_id")) == 0)


# ---- STEP 2: Data types and duplicate reviews --------------------------------
# read_csv already reads the timestamps as date-times (POSIXct, UTC). We make
# that explicit and then check that no date was lost. Midnight values (all
# estimated delivery dates) are the ones that go missing if dates are turned
# into text and parsed again.
orders <- orders %>%
  mutate(across(c(order_purchase_timestamp, order_approved_at,
                  order_delivered_carrier_date, order_delivered_customer_date,
                  order_estimated_delivery_date), ~ as.POSIXct(.x, tz = "UTC")))
order_items <- order_items %>%
  mutate(shipping_limit_date = as.POSIXct(shipping_limit_date, tz = "UTC"))

stopifnot(sum(is.na(orders$order_purchase_timestamp))      == 0,
          sum(is.na(orders$order_estimated_delivery_date)) == 0,
          sum(is.na(order_items$shipping_limit_date))      == 0)

# Reviews: keep one review per order, the most recently answered one
reviews %>%                                   # do duplicates disagree on the score?
  group_by(order_id) %>%
  filter(n() > 1) %>%
  summarise(different_scores = n_distinct(review_score) > 1) %>%
  count(different_scores)

reviews_clean <- reviews %>%
  arrange(order_id, desc(review_answer_timestamp)) %>%
  distinct(order_id, .keep_all = TRUE) %>%
  mutate(review_score = as.integer(review_score)) %>%
  select(order_id, review_score, review_answer_timestamp)

nrow(reviews) - nrow(reviews_clean)           # 551 duplicate reviews removed
stopifnot(n_distinct(reviews_clean$order_id) == nrow(reviews_clean))


# ---- STEP 3: Scope -----------------------------------------------------------
# Very few orders before Jan 2017 and after Aug 2018, so we keep Jan 2017 to
# Aug 2018.
orders %>% count(month = format(order_purchase_timestamp, "%Y-%m")) %>% print(n = Inf)

orders_scoped <- orders %>%
  filter(order_purchase_timestamp >= as.POSIXct("2017-01-01", tz = "UTC"),
         order_purchase_timestamp <  as.POSIXct("2018-09-01", tz = "UTC")) %>%
  mutate(is_delivered    = order_status == "delivered",
         is_canceled     = order_status %in% c("canceled", "unavailable"),
         # The seller's part is done once the order is with the carrier:
         # delivered or shipped orders with a carrier handover date
         reached_carrier = order_status %in% c("delivered", "shipped") &
           !is.na(order_delivered_carrier_date))

nrow(orders) - nrow(orders_scoped)            # 349 orders outside the window
orders_scoped %>% count(order_status, sort = TRUE)


# ---- STEP 4: Missing values and impossible dates -----------------------------
colSums(is.na(orders_scoped))
colSums(is.na(order_items))                   # no missing values

# Seller leg: a handover before the purchase is impossible
orders_scoped <- orders_scoped %>%
  mutate(seller_date_problem  = coalesce(order_delivered_carrier_date <
                                           order_purchase_timestamp, FALSE),
         # Carrier leg: delivered but no delivery date, or delivered before handover
         carrier_date_problem = (is_delivered & is.na(order_delivered_customer_date)) |
           coalesce(order_delivered_customer_date <
                      order_delivered_carrier_date, FALSE))

orders_scoped %>% count(seller_date_problem, carrier_date_problem)

# Handover BEFORE payment approval happens in about 1,350 orders, mostly by
# less than a day. Approval is a payment step on Olist's side, not a seller
# action, so we measure the seller's handover time from the PURCHASE and judge
# punctuality against the seller's own deadline (shipping_limit_date).
orders_scoped %>%
  filter(reached_carrier) %>%
  summarise(handover_before_approval = sum(order_delivered_carrier_date <
                                             order_approved_at, na.rm = TRUE))

# Prices: strongly right-skewed but plausible, so nothing is removed
summary(order_items$price)
ggplot(order_items, aes(price)) +
  geom_histogram(bins = 60, fill = "steelblue") +
  scale_x_log10() +
  labs(title = "Item price distribution (log scale)", x = "Price (BRL)", y = "Items") +
  theme_minimal()


# ---- STEP 5: Combine the tables ----------------------------------------------
# 5a. orders_full: one row per order
orders_full <- orders_scoped %>%
  left_join(reviews_clean, by = "order_id") %>%
  mutate(multi_seller = order_id %in% multi_seller_orders$order_id)
stopifnot(nrow(orders_full) == nrow(orders_scoped))

# 5b. Order-level fulfilment fields
orders_full <- orders_full %>%
  mutate(
    # Seller leg (scored): purchase -> handover to carrier
    seller_measurable = reached_carrier & !seller_date_problem,
    handover_days     = if_else(seller_measurable,
                                as.numeric(difftime(order_delivered_carrier_date,
                                                    order_purchase_timestamp, units = "days")),
                                NA_real_),
    # Carrier leg (context only): handover -> customer, and lateness vs the promise
    measurable        = is_delivered & !seller_date_problem & !carrier_date_problem,
    carrier_days      = if_else(measurable,
                                as.numeric(difftime(order_delivered_customer_date,
                                                    order_delivered_carrier_date, units = "days")),
                                NA_real_),
    delivery_days     = if_else(measurable,
                                as.numeric(difftime(order_delivered_customer_date,
                                                    order_purchase_timestamp, units = "days")),
                                NA_real_),
    days_late         = if_else(measurable,
                                as.numeric(as.Date(order_delivered_customer_date) -
                                             as.Date(order_estimated_delivery_date)),
                                NA_real_),
    is_late           = days_late > 0,
    low_review        = review_score <= 2
  )

# 5c. items_full: one row per item. The inner join applies the date window.
items_full <- order_items %>%
  inner_join(orders_full %>%
               select(order_id, order_status, order_purchase_timestamp,
                      order_delivered_carrier_date, is_delivered, is_canceled,
                      reached_carrier, seller_measurable, measurable, multi_seller,
                      handover_days, carrier_days, delivery_days, days_late, is_late,
                      review_score),
             by = "order_id") %>%
  mutate(
    # A handful of deadlines (12 items) lie more than 60 days, up to almost
    # 3 years, after the purchase. These are recording errors, so those items
    # get no punctuality score.
    deadline_problem   = as.numeric(difftime(shipping_limit_date, order_purchase_timestamp,
                                             units = "days")) > 60,
    # The seller's own deadline: was the item handed over in time?
    handover_days_late = if_else(seller_measurable & !deadline_problem,
                                 as.numeric(difftime(order_delivered_carrier_date,
                                                     shipping_limit_date, units = "days")),
                                 NA_real_),
    late_handover      = handover_days_late > 0
  )
stopifnot(nrow(items_full) == nrow(semi_join(order_items, orders_scoped, by = "order_id")))
sum(items_full$deadline_problem)            # 12 items

summary(orders_full %>% select(handover_days, carrier_days, delivery_days))
summary(items_full$handover_days_late)


# ---- STEP 6: One row per seller and order ------------------------------------
# Lateness and reviews are order-level facts. Reducing to seller x order first
# stops an order with 3 items from counting 3 times.
seller_orders <- items_full %>%
  group_by(seller_id, order_id) %>%
  summarise(order_purchase_timestamp = first(order_purchase_timestamp),
            is_delivered       = first(is_delivered),
            is_canceled        = first(is_canceled),
            seller_measurable  = first(seller_measurable),
            measurable         = first(measurable),
            multi_seller       = first(multi_seller),
            handover_days      = first(handover_days),
            handover_days_late = first(handover_days_late),  # one deadline per seller and order
            late_handover      = first(late_handover),
            carrier_days       = first(carrier_days),
            is_late            = first(is_late),
            review_score       = first(review_score),
            order_revenue      = sum(price),
            n_items            = n(),
            .groups = "drop") %>%
  # Seller metrics use single-seller orders only: in multi-seller orders the
  # handover date and the review cannot be attributed to one seller
  mutate(scored = seller_measurable & !multi_seller & !is.na(late_handover))

seller_orders %>% count(scored)


# ---- STEP 7: Seller scorecard ------------------------------------------------
seller_scorecard <- seller_orders %>%
  group_by(seller_id) %>%
  summarise(
    n_orders              = n(),
    n_scored_orders       = sum(scored),
    first_sale            = min(order_purchase_timestamp),
    last_sale             = max(order_purchase_timestamp),
    # Seller fulfilment (explanatory)
    late_handover_rate    = mean(late_handover[scored]),
    avg_days_late_if_late = mean(handover_days_late[scored & late_handover]),
    median_handover_days  = median(handover_days[scored]),
    cancel_rate           = mean(is_canceled),
    # Customer satisfaction (outcome): delivered single-seller orders
    avg_review_score      = mean(review_score[is_delivered & !multi_seller], na.rm = TRUE),
    low_review_rate       = mean(review_score[is_delivered & !multi_seller] <= 2, na.rm = TRUE),
    # Carrier leg (context only, not used to rank sellers)
    median_carrier_days   = median(carrier_days[scored], na.rm = TRUE),
    late_delivery_rate    = mean(is_late[scored], na.rm = TRUE),
    # Revenue at stake (prioritisation, not an outcome)
    revenue               = sum(order_revenue[!is_canceled]),
    avg_order_value       = mean(order_revenue[!is_canceled]),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ replace(.x, is.nan(.x), NA)))   # no data -> NA

# Rates based on a handful of orders are unreliable: require 30 scored orders
min_orders <- 30
seller_scorecard <- seller_scorecard %>%
  mutate(enough_data = n_scored_orders >= min_orders)
seller_scorecard %>% count(enough_data)

# Benchmark: difference from the median seller with enough data
bench <- seller_scorecard %>%
  filter(enough_data) %>%
  summarise(median_late_handover = median(late_handover_rate),
            median_review        = median(avg_review_score, na.rm = TRUE))

seller_scorecard <- seller_scorecard %>%
  mutate(late_handover_vs_median = late_handover_rate - bench$median_late_handover,
         review_vs_median        = avg_review_score   - bench$median_review)

# Priority flag (first version, to discuss in the group): enough data,
# revenue at or above the median, and a poor seller-side record, i.e. late
# handover in more than 10% of orders OR an average review below 3.8
seller_scorecard <- seller_scorecard %>%
  mutate(priority_flag = enough_data &
           revenue >= median(revenue[enough_data]) &
           (late_handover_rate > 0.10 | coalesce(avg_review_score < 3.8, FALSE)))

# Auxiliary: seller location for the dashboard (labels and map/filter only)
seller_scorecard <- seller_scorecard %>%
  left_join(sellers %>% select(seller_id, seller_city, seller_state), by = "seller_id")
stopifnot(sum(is.na(seller_scorecard$seller_state)) == 0)

seller_scorecard %>% filter(priority_flag) %>% arrange(desc(revenue)) %>% head(20)


# ---- Export ------------------------------------------------------------------
tibble(table = c("orders_full", "items_full", "seller_scorecard"),
       rows  = c(nrow(orders_full), nrow(items_full), nrow(seller_scorecard)))

dir.create("clean_data", showWarnings = FALSE)
write_csv(orders_full,      "clean_data/orders_full.csv")
write_csv(items_full,       "clean_data/items_full.csv")
write_csv(seller_scorecard, "clean_data/seller_scorecard.csv")

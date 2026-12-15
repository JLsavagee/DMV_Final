# Section 4 | Olist exploratory data analysis
# R >= 4.1, data.table, ggplot2. Run from the project root:
# Rscript Olist_Section_4_EDA.R data section4_results
# Arguments: directory containing the original CSVs, output directory.
# Defaults: data/ (or working directory), section4_results/.
# Uses raw tables so no personal working directory or preparation outputs are needed.
# Reproduces the revised Section 3 sample, distinct from the original revenue screen.
library(data.table)
library(ggplot2)
args <- commandArgs(trailingOnly = TRUE)
src <- if (length(args)) args[1] else if (dir.exists("data")) "data" else "."
out <- if (length(args) >= 2) args[2] else "section4_results"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
read_source <- function(name, cols) {
  path <- file.path(src, paste0("olist_", name, "_dataset.csv"))
  # Quoted review comments include embedded line breaks.
  as.data.table(read.csv(path, colClasses = "character", na.strings = c("", "NA"),
                         comment.char = "", check.names = FALSE))[, ..cols]
}
save_table <- function(x, name) {
  fwrite(x, file.path(out, paste0(name, ".csv")))
  cat("\n", name, "\n")
  print(x)
}
o <- read_source("orders", c("order_id", "order_status", "order_purchase_timestamp",
    "order_delivered_carrier_date", "order_delivered_customer_date", "order_estimated_delivery_date"))
i <- read_source("order_items", c("order_id", "order_item_id", "seller_id", "shipping_limit_date"))
r <- read_source("order_reviews", c("order_id", "review_answer_timestamp", "review_score"))
stopifnot(!anyDuplicated(o$order_id), !anyDuplicated(i, by = c("order_id", "order_item_id")))
# Timestamps are fixed-width ISO local times. No time zone conversion.
o <- o[order_purchase_timestamp >= "2017-01-01" & order_purchase_timestamp < "2018-09-01"]
o[, month := substr(order_purchase_timestamp, 1, 7)]
setorder(r, order_id, -review_answer_timestamp, na.last = TRUE)
# Stable input order breaks ties, matching the preparation script.
reviews <- r[, .(score = as.integer(review_score[1]), answered = review_answer_timestamp[1],
                  responses = .N), by = order_id]
items <- i[, .(seller = seller_id[1], sellers = uniqueN(seller_id), basket = .N,
               deadline = if (anyNA(shipping_limit_date)) NA_character_ else min(shipping_limit_date)),
           by = order_id]
x <- merge(merge(o, items, by = "order_id", all.x = TRUE), reviews, by = "order_id", all.x = TRUE)
stopifnot(nrow(x) == nrow(o))
# A handover after the earliest deadline breaches at least one item's deadline.
v <- x[order_status == "delivered" & sellers == 1 & !is.na(seller) & score %in% 1:5 &
       !is.na(deadline) & !is.na(order_estimated_delivery_date) &
       order_purchase_timestamp <= order_delivered_carrier_date &
       order_delivered_carrier_date <= order_delivered_customer_date]
v[, `:=`(miss = order_delivered_carrier_date > deadline,
         late = as.Date(order_delivered_customer_date) > as.Date(order_estimated_delivery_date),
         early = answered < order_delivered_customer_date, low = score <= 2)]
stopifnot(nrow(o) == 99092L, nrow(v) == 94141L, !anyDuplicated(v$order_id), !anyNA(v$early))

# 4.1 Purchase cohorts. All scoped orders and analysis orders have different denominators.
monthly <- merge(o[, .(purchases = .N, delivered = sum(order_status == "delivered")), by = month],
  v[, .(analysed = .N, handover_rate = mean(miss), low_rate = mean(low),
        gap_pp = 100 * (mean(low[miss]) - mean(low[!miss]))), by = month], by = "month")
save_table(monthly, "monthly")
# 4.2 Seller concentration and performance
seller_stats <- function(d) d[, .(orders = .N, handover = mean(miss), delivery = mean(late),
    poor = mean(low), joint = sum(miss & low)), by = seller]
s <- seller_stats(v)
eligible <- s[orders >= 30]
stopifnot(sum(s$orders) == nrow(v), nrow(eligible) == 609L)
save_table(s[, .(sellers = .N, median_orders = median(orders), singletons = sum(orders == 1),
  maximum = max(orders), top10_orders = sum(head(sort(orders, decreasing = TRUE), 10)),
  eligible_orders = sum(orders[orders >= 30]))], "activity")
save_table(melt(eligible[, .(seller, orders = as.numeric(orders), handover, delivery, poor)], id.vars = "seller", measure.vars = c("orders", "handover", "delivery", "poor"))[
  , .(q25 = quantile(value, .25), median = median(value), q75 = quantile(value, .75),
      zero = sum(value == 0)), by = variable], "distribution")
# 4.3 Ratings
save_table(v[, .(orders = .N, share = .N / nrow(v)), by = score][order(score)], "ratings")
save_table(v[, .(mean_score = mean(score), median_score = median(score), low = sum(low),
  poor = mean(low), missed = sum(miss), handover = mean(miss), delivered_late = sum(late))], "overview")
# 4.4 Order-level association
save_table(v[, .(orders = .N, negative = sum(low), rate = mean(low), mean_score = mean(score),
  delivery_rate = mean(late)), by = miss][order(miss)], "handover")
cells <- v[, .(orders = .N, negative = sum(low), rate = mean(low)), by = .(miss, late)][order(late, miss)]
save_table(cells, "handover_by_delivery")
save_table(v[, .N, by = .(early, late)], "timing")
# 4.5 Reference rates weight each order equally. Seller correlations weight each seller equally.
href <- mean(v$miss)
lref <- mean(v$low)
flag <- function(z) z$handover > href & z$poor > lref & z$joint > 0
eligible[, candidate := flag(eligible)]
save_table(eligible[, .(sellers = .N, orders = sum(orders), joint_cases = sum(joint)),
                    by = .(above_handover = handover > href, above_low = poor > lref, candidate)], "screen")
# Local diagnostic extract uses source seller keys. Do not publish these keys.
fwrite(eligible[order(-candidate, -joint, -orders)], file.path(out, "seller_diagnostics_local.csv"))
# 4.6 Sensitivity. Recalculate seller eligibility within each sample.
robust <- function(d, label) {
  z <- seller_stats(d)
  timely <- mean(d[miss == FALSE, low])
  missed <- mean(d[miss == TRUE, low])
  rbindlist(lapply(c(20, 30, 50), function(k) {
    a <- z[orders >= k]
    data.table(sample = label, orders = nrow(d), timely = timely, missed = missed,
      gap_pp = 100 * (missed - timely), minimum = k, sellers = nrow(a),
      rho = cor(a$handover, a$poor, method = "spearman"), flagged_fixed_refs = sum(flag(a)))
  }))
}
save_table(rbind(robust(v, "Main"), robust(v[early == FALSE], "At or after receipt"),
                 robust(v[basket == 1], "Single item"), robust(v[responses == 1], "One response")),
           "sensitivity")
# Compare orders within the same seller, requiring observations in both groups.
# This removes differences in seller composition but does not control for order mix.
paired <- v[seller %in% eligible$seller, .(missed = sum(miss), timely = sum(!miss),
    gap_pp = 100 * (mean(low[miss]) - mean(low[!miss]))), by = seller]
save_table(rbindlist(lapply(c(1, 5, 10), function(k) {
  paired[missed >= k & timely >= k, .(min_per_group = k, sellers = .N,
    positive = sum(gap_pp > 0), median_gap_pp = median(gap_pp))]
})), "within_seller")
# Charts reproduce the order and seller comparisons. No seller identifiers in the images.
plot_out <- function(p, name) ggsave(file.path(out, paste0(name, ".png")), plot = p,
    width = 8, height = 4.6, dpi = 180, bg = "white")
pct <- scales::label_percent(accuracy = 1)
base <- theme_minimal(base_size = 12) + theme(panel.grid.minor = element_blank())
plot_out(ggplot(monthly, aes(as.Date(paste0(month, "-01")), purchases)) +
    geom_col(fill = "#215875", width = 24) + scale_x_date(date_breaks = "3 months", date_labels = "%b %y") +
    labs(title = "Orders by purchase month", x = NULL, y = "All orders") + base, "monthly_orders")
plot_out(ggplot(cells, aes(ifelse(late, "Late delivery", "Timely delivery"),
    rate, fill = ifelse(miss, "Late", "On time"))) +
    geom_col(position = position_dodge(.8), width = .72) +
    geom_text(aes(label = sprintf("%.1f%%", 100 * rate)), position = position_dodge(.8), vjust = -.4) +
    scale_fill_manual(values = c("Late" = "#B54820", "On time" = "#215875")) +
    scale_y_continuous(labels = pct, expand = expansion(mult = c(0, .12))) +
    labs(title = "Low reviews by handover and delivery timing", x = NULL,
         y = "Share rated 1 or 2", fill = "Handover") + base, "low_reviews")
plot_out(ggplot(eligible, aes(handover, poor)) +
    geom_vline(xintercept = href, linetype = 2) + geom_hline(yintercept = lref, linetype = 2) +
    geom_point(aes(colour = candidate), alpha = .65, size = 2) +
    scale_colour_manual(values = c("FALSE" = "#215875", "TRUE" = "#B54820"),
                        labels = c("Other eligible sellers", "Review first")) +
    scale_x_continuous(labels = pct) + scale_y_continuous(labels = pct) +
    labs(title = "Seller performance across qualifying orders",
         subtitle = "At least 30 orders per seller. Dashed lines show pooled order rates.",
         x = "Late handovers", y = "Low reviews", colour = NULL) +
    base + theme(legend.position = "bottom"), "seller_comparison")
capture.output(sessionInfo(), file = file.path(out, "sessionInfo.txt"))

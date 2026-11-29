# Run from the repository root: Rscript goal_1.R [plot-file.pdf]
# Requires DBI and RSQLite. Use Git LFS to retrieve olist.sqlite.
# SQL definitions are also installed as temporary views for the source database.
run_goal_1 <- function() {
  connection <- DBI::dbConnect(RSQLite::SQLite(), "olist.sqlite",
                               flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(connection), add = TRUE)
  sql <- paste(readLines("goal_1_views.sql", warn = FALSE), collapse = "\n")
  statements <- strsplit(sql, ";", fixed = TRUE)[[1]]
  for (statement in trimws(statements)) {
    if (nzchar(statement)) {
      DBI::dbExecute(connection, sub("^CREATE VIEW", "CREATE TEMP VIEW", statement))
    }
  }
  if (!interactive()) {
    args <- commandArgs(trailingOnly = TRUE)
    grDevices::pdf(if (length(args)) args[1] else "goal_1_plots.pdf",
                   width = 10, height = 7)
    on.exit(grDevices::dev.off(), add = TRUE)
  }

  query <- function(sql) DBI::dbGetQuery(connection, sql)
  show <- function(title, data) {
    cat("\n", title, "\n", sep = "")
    print(data, row.names = FALSE)
  }
  add_rate <- function(data) {
    data$late_pct <- 100 * data$late_orders / data$eligible_orders
    data
  }
  reconcile_delivery <- function(data) {
    stopifnot(sum(data$eligible_orders) == sum(weekday$eligible_orders),
              sum(data$late_orders) == sum(weekday$late_orders))
  }
  show_extremes <- function(title, data, metric) {
    if (!nrow(data)) return(invisible(NULL))
    rates <- data[[metric]]
    show(paste(title, "— lowest"), data[rates == min(rates), ])
    show(paste(title, "— highest"), data[rates == max(rates), ])
  }

  # Connect Goal 1 to the Olist database
  weekday <- query("SELECT weekday, COUNT(*) AS eligible_orders, SUM(late) AS late_orders
                    FROM Goal1DeliveryOrders GROUP BY weekday ORDER BY weekday")
  weekday$purchase_weekday <- c("Sunday", "Monday", "Tuesday", "Wednesday", "Thursday",
                                "Friday", "Saturday")[as.integer(weekday$weekday) + 1L]
  weekday <- weekday[order((as.integer(weekday$weekday) + 6L) %% 7L), ]
  weekday <- add_rate(weekday)
  stopifnot(sum(weekday$eligible_orders) ==
              query("SELECT COUNT(DISTINCT order_id) AS n FROM Goal1DeliveryOrders")$n)
  show("Late deliveries by purchase weekday", weekday)
  plot(seq_len(nrow(weekday)), weekday$late_pct, xaxt = "n", pch = 19,
       xlab = "Purchase weekday", ylab = "Late orders (%)")
  axis(1, seq_len(nrow(weekday)), weekday$purchase_weekday)

  # Summarize late deliveries by purchase month
  monthly <- add_rate(query("SELECT * FROM Goal1MonthlyDelivery ORDER BY purchase_month"))
  reconcile_delivery(monthly)
  purchase_coverage <- query("SELECT MIN(date(order_purchase_timestamp)) AS first_date,
                                     MAX(date(order_purchase_timestamp)) AS last_date
                              FROM ordersT")
  month_date <- as.Date(paste0(monthly$purchase_month, "-01"))
  month_end <- seq(min(month_date), max(month_date) + 32, by = "month")
  month_end <- month_end[match(month_date, month_end) + 1L] - 1
  monthly$partial_coverage <- month_date < as.Date(purchase_coverage$first_date) |
    month_end > as.Date(purchase_coverage$last_date)
  monthly$low_volume <- monthly$eligible_orders < 100L
  show("Monthly late-delivery summary", monthly)

  # Plot monthly late rates and identify extremes
  show_extremes("Monthly late-rate extremes (all observed months)", monthly, "late_pct")
  show_extremes("Monthly late-rate extremes (complete calendar coverage and at least 100 orders)",
                monthly[!monthly$partial_coverage & !monthly$low_volume, ], "late_pct")
  plot(month_date, monthly$late_pct, type = "b", pch = 19,
       xlab = "Purchase month", ylab = "Late orders (%)",
       main = "Monthly late-delivery rate")
  points(month_date[monthly$partial_coverage], monthly$late_pct[monthly$partial_coverage],
         pch = 1, cex = 1.6)

  # Map delivery states to Brazilian regions
  region_audit <- query("SELECT COUNT(*) AS eligible_orders, SUM(late) AS late_orders,
                                COUNT(DISTINCT order_id) AS unique_orders
                         FROM Goal1RegionalDeliveryOrders")
  stopifnot(region_audit$eligible_orders == region_audit$unique_orders)
  reconcile_delivery(region_audit)

  # Rank regions by late rate and delivery volume
  regional <- add_rate(query("SELECT * FROM Goal1RegionalDelivery"))
  reconcile_delivery(regional)
  regional$share_of_late_orders_pct <- 100 * regional$late_orders / sum(regional$late_orders)
  regional <- regional[order(-regional$late_pct), ]
  show("Regional late-delivery rates and volumes", regional)
  known_regions <- subset(regional, region != "Unknown")
  show_extremes("Regional late-rate extremes", known_regions, "late_pct")
  show("Region with the most late orders",
       known_regions[known_regions$late_orders == max(known_regions$late_orders), ])

  # Calculate Monday and Sunday gaps within months and regions
  strata <- query("SELECT * FROM Goal1WeekdayDeliveryStrata")
  stopifnot(sum(strata$monday_orders) == weekday$eligible_orders[weekday$weekday == "1"],
            sum(strata$sunday_orders) == weekday$eligible_orders[weekday$weekday == "0"],
            sum(strata$monday_late) == weekday$late_orders[weekday$weekday == "1"],
            sum(strata$sunday_late) == weekday$late_orders[weekday$weekday == "0"])
  gap_by <- function(group) {
    counts <- c("monday_orders", "sunday_orders", "monday_late", "sunday_late")
    result <- aggregate(strata[counts], list(group = strata[[group]]), sum)
    result$monday_pct <- ifelse(result$monday_orders > 0,
                               100 * result$monday_late / result$monday_orders, NA_real_)
    result$sunday_pct <- ifelse(result$sunday_orders > 0,
                               100 * result$sunday_late / result$sunday_orders, NA_real_)
    result$gap_pp <- result$monday_pct - result$sunday_pct
    result
  }
  monthly_gap <- gap_by("purchase_month")
  regional_gap <- gap_by("region")
  show("Monday minus Sunday by month", monthly_gap)
  show("Monday minus Sunday by region", regional_gap)

  # Plot weekday gaps and flag sparse comparisons
  plot_gaps <- function(result, title) {
    usable <- result[is.finite(result$gap_pp), ]
    if (!nrow(usable)) return(invisible(NULL))
    sparse <- pmin(usable$monday_orders, usable$sunday_orders) < 30L
    dotchart(usable$gap_pp, labels = usable$group, pch = ifelse(sparse, 1L, 19L),
             xlim = range(c(0, usable$gap_pp)), xlab = "Monday minus Sunday (percentage points)",
             main = title)
    abline(v = 0, lty = 2)
    mtext("Open circles: fewer than 30 eligible orders on either day", side = 1, line = 3)
  }
  plot_gaps(monthly_gap, "Weekday gap by purchase month")
  plot_gaps(regional_gap, "Weekday gap by delivery region")
  show("Direction of weekday gaps with at least 30 orders on each day", rbind(
    data.frame(grouping = "Month", t(table(factor(sign(monthly_gap$gap_pp[
      pmin(monthly_gap$monday_orders, monthly_gap$sunday_orders) >= 30L]),
      levels = c(-1, 0, 1), labels = c("Monday lower", "Equal", "Monday higher"))))),
    data.frame(grouping = "Region", t(table(factor(sign(regional_gap$gap_pp[
      pmin(regional_gap$monday_orders, regional_gap$sunday_orders) >= 30L]),
      levels = c(-1, 0, 1), labels = c("Monday lower", "Equal", "Monday higher")))))
  ))

  # Measure the severity of late deliveries by region
  late_orders <- query("SELECT * FROM Goal1LateDeliverySeverity")
  stopifnot(all(late_orders$days_past_promise >= 1),
            nrow(late_orders) == sum(regional$late_orders))
  median_delay <- aggregate(days_past_promise ~ region, late_orders, median)
  names(median_delay)[2] <- "median_days_late"
  late_orders$over_seven_pct <- 100 * (late_orders$days_past_promise > 7)
  long_delay <- aggregate(over_seven_pct ~ region, late_orders, mean)
  severity <- merge(merge(regional, median_delay, by = "region", all.x = TRUE),
                    long_delay, by = "region", all.x = TRUE)
  show("Regional severity (over-seven-day share is among late orders)",
       severity[order(-severity$late_pct), ])

  # Standardize weekday rates to a shared month and region mix
  # Exclude unknown geography and strata with fewer than 30 orders on either day.
  standardization_min_orders <- 30L
  common <- subset(strata, region != "Unknown" &
                     monday_orders >= standardization_min_orders &
                     sunday_orders >= standardization_min_orders)
  if (nrow(common)) {
    pooled <- common$monday_orders + common$sunday_orders
    weekday_comparison <- data.frame(
      comparison = c("All eligible Monday and Sunday orders",
                     "Raw on common strata", "Weighted on common strata"),
      monday_pct = 100 * c(sum(strata$monday_late) / sum(strata$monday_orders),
                           sum(common$monday_late) / sum(common$monday_orders),
                           weighted.mean(common$monday_late / common$monday_orders, pooled)),
      sunday_pct = 100 * c(sum(strata$sunday_late) / sum(strata$sunday_orders),
                           sum(common$sunday_late) / sum(common$sunday_orders),
                           weighted.mean(common$sunday_late / common$sunday_orders, pooled))
    )
    weekday_comparison$gap_pp <- weekday_comparison$monday_pct - weekday_comparison$sunday_pct
    show("Weekday gap before and after standardization", weekday_comparison)
    show("Common-strata coverage", data.frame(
      strata = nrow(common), monday_orders = sum(common$monday_orders),
      sunday_orders = sum(common$sunday_orders),
      monday_coverage_pct = 100 * sum(common$monday_orders) / sum(strata$monday_orders),
      sunday_coverage_pct = 100 * sum(common$sunday_orders) / sum(strata$sunday_orders)
    ))
  } else {
    message("No month-region groups qualify for weekday standardization.")
  }

  # Audit and resolve missing category translations
  show("Missing source translations", query("SELECT * FROM Goal1CategoryTranslationAudit"))

  # Rank category buyer shares in Sao Paulo and Rio de Janeiro
  focus_categories <- c("health_beauty", "watches_gifts", "bed_bath_table")
  city_buyers <- query("SELECT * FROM Goal1CityCategoryBuyerShares")
  city_buyers$category_rank <- ave(-city_buyers$buyer_pct, city_buyers$state,
                                  FUN = function(x) rank(x, ties.method = "min"))
  city_buyers <- city_buyers[order(city_buyers$state, city_buyers$category_rank,
                                 city_buyers$category), ]
  stopifnot(all(city_buyers$buyers <= city_buyers$shoppers))
  show("Top city categories and original comparison categories",
       subset(city_buyers, category_rank <= 5 | category %in% focus_categories))

  # Calculate quarterly category buyer shares and city gaps
  quarterly <- query("SELECT * FROM Goal1QuarterlyCityCategoryShares")
  quarterly_gap <- merge(subset(quarterly, state == "SP", select = -c(city, state)),
                         subset(quarterly, state == "RJ", select = -c(city, state)),
                         by = c("quarter", "category"), all = TRUE, suffixes = c("_sp", "_rj"))
  quarterly_gap$gap_pp <- quarterly_gap$buyer_pct_sp - quarterly_gap$buyer_pct_rj
  quarter_start <- function(quarter) {
    as.Date(sprintf("%s-%02d-01", substr(quarter, 1, 4),
                    3L * as.integer(substr(quarter, 7, 7)) - 2L))
  }
  purchase_quarter <- function(date) {
    paste0(substr(date, 1, 4), "-Q", (as.integer(substr(date, 6, 7)) - 1L) %/% 3L + 1L)
  }
  quarterly_gap$partial_coverage <-
    quarter_start(purchase_quarter(purchase_coverage$first_date)) < as.Date(purchase_coverage$first_date) &
    quarterly_gap$quarter == purchase_quarter(purchase_coverage$first_date)
  last_quarter <- quarter_start(purchase_quarter(purchase_coverage$last_date))
  last_quarter_end <- seq(last_quarter, by = "3 months", length.out = 2)[2] - 1
  quarterly_gap$partial_coverage <- quarterly_gap$partial_coverage |
    quarterly_gap$quarter == purchase_quarter(purchase_coverage$last_date) &
    as.Date(purchase_coverage$last_date) < last_quarter_end
  show("Quarterly category gaps (São Paulo minus Rio de Janeiro)", quarterly_gap)

  # Plot city category gaps over time
  for (category_name in focus_categories) {
    series <- subset(quarterly_gap, category == category_name)
    if (!any(is.finite(series$gap_pp))) next
    series <- series[order(series$quarter), ]
    quarters <- quarter_start(series$quarter)
    plot(quarters, series$gap_pp, type = "b", pch = 19,
         ylim = range(c(0, series$gap_pp), na.rm = TRUE),
         xlab = "Purchase quarter", ylab = "São Paulo minus Rio (percentage points)",
         main = gsub("_", " ", category_name))
    abline(h = 0, lty = 2)
    low_volume <- !is.na(series$shoppers_sp) & !is.na(series$shoppers_rj) &
      pmin(series$shoppers_sp, series$shoppers_rj) < 100L
    flagged <- series$partial_coverage | low_volume
    points(quarters[flagged], series$gap_pp[flagged], pch = 1, cex = 1.6)
    mtext("Circled points: partial quarter or fewer than 100 shoppers in either city",
          side = 1, line = 3)
  }

  # Compare buyer share and merchandise spending share
  spending <- query("SELECT * FROM Goal1CityCategorySpending")
  source_items <- query("SELECT o.state, COUNT(*) AS items,
                                SUM(CAST(i.price AS REAL)) AS merchandise_spending
                         FROM Goal1CityOrders o JOIN order_itemsT i USING (order_id)
                         GROUP BY o.state ORDER BY o.state")
  category_totals <- aggregate(cbind(items, merchandise_spending) ~ state, spending, sum)
  stopifnot(identical(as.character(source_items$state), as.character(category_totals$state)),
            all(source_items$items == category_totals$items),
            isTRUE(all.equal(source_items$merchandise_spending,
                             category_totals$merchandise_spending)))
  comparison <- merge(spending, city_buyers, by = c("city", "state", "category"), all.x = TRUE)
  # Spending includes all item prices, including unknown categories, and excludes freight.
  display_categories <- union(focus_categories,
                              city_buyers$category[city_buyers$category_rank <= 5])
  show("Buyer reach and merchandise spending share",
       subset(comparison, category %in% display_categories))
  show("Spending retained in the unknown-category denominator",
       subset(spending, category == "Unknown category"))
}

run_goal_1()

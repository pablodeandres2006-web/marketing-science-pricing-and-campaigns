# R code extracted from the coursework Quarto file.

read_coursework_csv <- function(filename) {
  first_line <- readLines(filename, n = 1, warn = FALSE)
  skip_title <- length(first_line) == 1L && !grepl(",", first_line, fixed = TRUE)
  read.csv(filename, skip = as.integer(skip_title))
}

coffee <- read_coursework_csv("coffee_market.csv")
marginal_cost <- 4

ols <- lm(log(quantity) ~ log(price) + log(income), data = coffee)
summary(ols)

eta_ols <- coef(ols)[["log(price)"]]
ols_formula_price <- marginal_cost * eta_ols / (1 + eta_ols)
round(ols_formula_price, 2)

first_stage <- lm(log(price) ~ arabica_cost + log(income), data = coffee)
income_only <- lm(log(price) ~ log(income), data = coffee)

summary(first_stage)
instrument_test <- anova(income_only, first_stage)
instrument_test
cost_pass_through_pct <- 100 * expm1(coef(first_stage)[["arabica_cost"]])

demand_iv <- AER::ivreg(
  log(quantity) ~ log(price) + log(income) |
    arabica_cost + log(income),
  data = coffee
)
summary(demand_iv, diagnostics = TRUE)
eta_iv <- coef(demand_iv)[["log(price)"]]

optimal_price <- marginal_cost * eta_iv / (1 + eta_iv)
markup_pct <- 100 * (optimal_price / marginal_cost - 1)
round(c(price_gbp = optimal_price, markup_pct = markup_pct), 2)

geo <- read_coursework_csv("geo_campaign.csv")
weekly <- aggregate(sales ~ week + treat, data = geo, FUN = mean)
sales_by_group <- xtabs(sales ~ week + treat, data = weekly)
weekly_gap <- sales_by_group[, "1"] - sales_by_group[, "0"]
pre_gap <- range(weekly_gap[1:4])
post_gap <- mean(weekly_gap[5:8])
weekly$group <- factor(weekly$treat, labels = c("Control", "Treated"))

ggplot2::ggplot(weekly, ggplot2::aes(week, sales, colour = group)) +
  ggplot2::geom_line(linewidth = 0.8) +
  ggplot2::geom_point(size = 2) +
  ggplot2::geom_vline(xintercept = 4.5, linetype = "dashed") +
  ggplot2::scale_x_continuous(breaks = 1:8) +
  ggplot2::scale_colour_manual(values = c("#3B5470", "#A94728")) +
  ggplot2::labs(x = "Week", y = "Revenue per 1,000 households (£)", colour = NULL) +
  ggplot2::theme_minimal(base_size = 11) +
  ggplot2::theme(legend.position = "top")

geo_pre <- subset(geo, week <= 4)
geo_pre$placebo_post <- as.integer(geo_pre$week >= 3)
placebo <- lm(sales ~ treat * placebo_post, data = geo_pre)
summary(placebo)

city_se <- function(model, term = "treat:post") {
  vcov_city <- sandwich::vcovCL(model, cluster = ~ city)
  sqrt(vcov_city[term, term])
}
city_df <- length(unique(geo$city)) - 1L
city_critical <- qt(0.975, df = city_df)
placebo_term <- "treat:placebo_post"
placebo_ci <- coef(placebo)[[placebo_term]] +
  c(-1, 1) * city_critical * city_se(placebo, placebo_term)
round(placebo_ci, 2)

did <- lm(sales ~ treat * post, data = geo)
summary(did)

weekly_spend <- 4
contribution_margin <- 0.50
sales_lift <- coef(did)[["treat:post"]]

lift_ci <- sales_lift + c(-1, 1) * city_critical * city_se(did)
round(c(
  iroas = sales_lift / weekly_spend,
  iroas_ci_lower = lift_ci[1] / weekly_spend,
  iroas_ci_upper = lift_ci[2] / weekly_spend,
  net_contribution_gbp = sales_lift * contribution_margin - weekly_spend
), 2)

did_income <- lm(sales ~ treat * post + baseline_income, data = geo)
summary(did_income)

interaction_did <- function(model) {
  coef(summary(model))["treat:post", c("Estimate", "Std. Error")]
}
round(cbind(
  rbind(unadjusted = interaction_did(did),
        income_adjusted = interaction_did(did_income)),
  `City-clustered SE` = c(city_se(did), city_se(did_income))
), 3)

did_tickets <- lm(sales ~ treat * post + support_tickets, data = geo)
summary(did_tickets)
round(rbind(unadjusted = interaction_did(did),
            income_adjusted = interaction_did(did_income),
            tickets_adjusted = interaction_did(did_tickets)), 3)

ticket_model <- lm(support_tickets ~ treat * post, data = geo)
ticket_lift <- coef(ticket_model)[["treat:post"]]
ticket_ci <- ticket_lift + c(-1, 1) * city_critical * city_se(ticket_model)
round(c(ticket_lift = ticket_lift, lower = ticket_ci[1], upper = ticket_ci[2]), 2)

required_per_group <- function(control, treated) {
  result <- pwrss::power.z.twoprops(
    prob1 = treated, prob2 = control, alpha = 0.05,
    power = 0.80, alternative = "two.sided", verbose = 0
  )
  ceiling(result$n[1])
}

planned_win_rate <- 0.06
planned_att <- 0.05
itt_n <- required_per_group(0.08, 0.08 + planned_win_rate * planned_att)
ghost_n <- required_per_group(0.15, 0.15 + planned_att)
ghost_targeted_n <- ceiling(ghost_n / planned_win_rate)
c(itt_targeted = itt_n, ghost_winners = ghost_n,
  ghost_targeted = ghost_targeted_n)

auction <- read_coursework_csv("ad_auction.csv")
win_rate <- mean(auction$exposed[auction$treat == 1])

itt_model <- lm(converted ~ treat, data = auction)
selected_model <- lm(converted ~ treat, data = auction,
                     subset = treat == 0 | exposed == 1)
win_rate
summary(itt_model)
summary(selected_model)

itt <- coef(itt_model)[["treat"]]
att_from_itt <- itt / win_rate
auction_iv <- AER::ivreg(converted ~ exposed | treat, data = auction)
summary(auction_iv)
itt_se_pp <- 100 * coef(summary(itt_model))["treat", "Std. Error"]
rescaled_se_pp <- itt_se_pp / win_rate
c(att_from_itt = att_from_itt, att_iv = coef(auction_iv)[["exposed"]])

ghost_model <- lm(converted ~ treat, data = auction,
                  subset = exposed == 1 | ghost_ad == 1)
summary(ghost_model)
att_ghost <- coef(ghost_model)[["treat"]]
ghost_rate <- mean(auction$ghost_ad[auction$treat == 0])
non_winner_rates <- with(subset(auction, exposed == 0 & ghost_ad == 0),
                         tapply(converted, treat, mean))
control_winner_rate <- coef(ghost_model)[["(Intercept)"]]
winner_share_gap_pp <- 100 * (win_rate - ghost_rate) *
  (control_winner_rate - non_winner_rates[["0"]])
non_winner_gap_pp <- 100 * (1 - win_rate) *
  (non_winner_rates[["1"]] - non_winner_rates[["0"]])
break_even_ci <- 50 * confint(ghost_model)["treat", ]
round(c(
  treated_win_pct = 100 * win_rate,
  control_ghost_pct = 100 * ghost_rate,
  iv_se_pp = 100 * coef(summary(auction_iv))["exposed", "Std. Error"],
  ghost_se_pp = 100 * coef(summary(ghost_model))["treat", "Std. Error"],
  itt_pp = 100 * itt,
  ghost_implied_itt_pp = 100 * win_rate * att_ghost,
  iroas = 100 * att_ghost / 1.50,
  net_contribution_gbp = 50 * att_ghost - 1.50,
  break_even_spend_gbp = 50 * att_ghost,
  break_even_ci_lower_gbp = unname(break_even_ci[1]),
  break_even_ci_upper_gbp = unname(break_even_ci[2])
), 3)

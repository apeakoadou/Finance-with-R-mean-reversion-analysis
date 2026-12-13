# =============================================================================
# Mean Reversion in German Equities
# Do high-profitability firms fall back and low-profitability firms catch up?
#
# Kwaku Adou | R Finance project, University of Fribourg
#
# Data: annual Return on Invested Capital (ROIC, %) for German equities listed on
#       Xetra, 2008-2022, from Refinitiv Eikon Datastream (see data/README.md).
#
# Method: rank firms on ROIC in a base year, sort them into 5 equal portfolios
#         (quintiles), keep that assignment fixed, and track each portfolio's
#         average ROIC over the next 10 years. Repeated for base years 2008-2012.
#
# Run from the project root (open the .Rproj file in RStudio).
# Packages: install.packages("tidyverse")
# =============================================================================

library(tidyverse)


# --- 1. Load and clean the data ----------------------------------------------

raw <- read.csv("data/germany.csv", header = TRUE, row.names = 1)

roic <- raw[, sapply(raw, is.numeric)]                    # drop text columns (Datastream "#ERROR" / "$$ER" cells)
roic <- as.matrix(roic)
roic <- roic[, colSums(is.na(roic)) == 0]                 # keep firms with a complete 2008-2022 series
roic <- roic[, !grepl("ERROR", colnames(roic))]           # drop any remaining error columns
roic <- roic[, !apply(roic, 2, function(x) any(abs(x) > 100))]  # drop firms with |ROIC| > 100% (outliers)

cat("Firms in sample:", ncol(roic), "| Years:", rownames(roic)[1], "-", tail(rownames(roic), 1), "\n")


# --- 2. Portfolio analysis for one 10-year window ----------------------------

mean_reversion_analysis <- function(window, num_portfolios = 5) {
  num_companies  <- ncol(window)
  portfolio_size <- floor(num_companies / num_portfolios)

  # Rank firms on base-year ROIC (first row), highest first
  ranked <- order(window[1, ], decreasing = TRUE)

  # Equal-sized portfolios: 1 = highest ROIC, 5 = lowest.
  # Any remainder firms go to the last portfolio.
  assignment <- rep(num_portfolios, num_companies)
  assignment[ranked[seq_len(portfolio_size * num_portfolios)]] <-
    rep(seq_len(num_portfolios), each = portfolio_size)

  # Firms stay in their base-year portfolio; average ROIC per portfolio per year
  map_dfr(seq_len(nrow(window)), function(j) {
    tibble(
      year      = as.integer(rownames(window)[j]),
      year_id   = j,
      portfolio = paste("Portfolio", seq_len(num_portfolios)),
      avg_roic  = sapply(seq_len(num_portfolios),
                         function(p) mean(window[j, assignment == p]))
    )
  })
}


# --- 3. Run five experiments (base years 2008-2012) --------------------------

base_years <- 2008:2012

results <- map_dfr(base_years, function(b) {
  rows <- which(rownames(roic) == as.character(b)) + 0:9   # base year + 9 following years
  mean_reversion_analysis(roic[rows, ]) %>% mutate(base_year = b)
})

# Average across the five experiments by years since portfolio formation
summary_df <- results %>%
  group_by(portfolio, year_id) %>%
  summarise(avg_roic = mean(avg_roic), .groups = "drop")

print(summary_df %>% pivot_wider(names_from = portfolio, values_from = avg_roic), n = 10)


# --- 4. Save results and plots -----------------------------------------------

dir.create("results", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

write_csv(results,    "results/portfolio_roic_by_experiment.csv")
write_csv(summary_df, "results/portfolio_roic_average.csv")

# Main figure: average across all five experiments
p_avg <- ggplot(summary_df, aes(year_id, avg_roic, colour = portfolio)) +
  geom_hline(yintercept = 0, colour = "grey70") +
  geom_line(linewidth = 1) +
  geom_point(size = 1.8) +
  scale_x_continuous(breaks = 1:10) +
  labs(title    = "Portfolio performance over time",
       subtitle = "Average ROIC by base-year quintile, averaged over base years 2008-2012",
       x = "Year since portfolio formation", y = "Average ROIC (%)", colour = NULL) +
  theme_minimal(base_size = 12)

ggsave("figures/portfolio_performance.png", p_avg, width = 8, height = 5, dpi = 200)

# Detail figure: each experiment separately, in calendar years
p_exp <- ggplot(results, aes(year, avg_roic, colour = portfolio)) +
  geom_hline(yintercept = 0, colour = "grey70") +
  geom_line() +
  facet_wrap(~ base_year, ncol = 1, labeller = label_both) +
  labs(title = "Portfolio ROIC by experiment",
       x = "Year", y = "Average ROIC (%)", colour = NULL) +
  theme_minimal(base_size = 11)

ggsave("figures/portfolio_performance_by_experiment.png", p_exp, width = 8, height = 10, dpi = 200)

# TFG FY2025 Financial Statement Audit Analytics
# Source: The Foschini Group Limited, audited consolidated annual financial statements
# Year ended 31 March 2025
# Monetary amounts are in R millions unless otherwise stated.
#
# Before running:
# 1. Install packages once with install.packages(c("dplyr", "pdftools", "stringr", "readr"))
# 2. Set the working directory to the project root.
# 3. Select the TFG annual financial statements PDF when prompted.
#
# Important: Figures below were transcribed for this analysis and should be
# checked against the cited annual-report pages before external publication.

required_packages <- c("dplyr", "pdftools", "stringr", "readr")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop(
    "Install the following packages before running: ",
    paste(missing_packages, collapse = ", ")
  )
}

library(dplyr)

# -------------------------------------------------------------------------
# 1. Extract and inspect the annual financial statements PDF
# -------------------------------------------------------------------------

tfg_pdf_path <- file.choose()
tfg_pdf <- pdftools::pdf_text(tfg_pdf_path)

cat("Number of PDF pages:", length(tfg_pdf), "\n")
cat(tfg_pdf[1])

keywords <- c(
  "GROUP STATEMENT",
  "STATEMENT OF PROFIT OR LOSS",
  "STATEMENT OF FINANCIAL POSITION",
  "STATEMENT OF CASH FLOWS",
  "STATEMENT OF CHANGES IN EQUITY"
)

for (keyword in keywords) {
  cat("\n-----------------------------\n")
  cat(keyword, "\n")

  pages <- grep(keyword, tfg_pdf, ignore.case = TRUE)
  print(pages)
}

# Search for acquisition and valuation disclosures.
valuation_keywords <- c(
  "White Stuff",
  "Identifiable assets acquired and liabilities assumed",
  "relief from royalty",
  "royalty rate",
  "discount rate",
  "brand valuation",
  "fair value",
  "valuation technique"
)

for (keyword in valuation_keywords) {
  cat("\n-----------------------------\n")
  cat("Searching:", keyword, "\n")
  print(grep(keyword, tfg_pdf, ignore.case = TRUE))
}

# Inspect selected pages interactively after confirming page numbers
# against the PDF. PDF page numbers can differ from printed report numbers.
# Example:
# cat(tfg_pdf[24])

# -------------------------------------------------------------------------
# 2. Financial position dataset
# -------------------------------------------------------------------------

financial_position <- data.frame(
  Company = "TFG",
  Item = c(
    "Property, plant and equipment",
    "Goodwill and intangible assets",
    "Right-of-use assets",
    "Investments",
    "Insurance contract assets",
    "Deferred taxation assets",
    "Total non-current assets",
    "Inventory",
    "Trade receivables - retail",
    "Other receivables and prepayments",
    "Concession receivables",
    "Taxation receivables",
    "Cash and cash equivalents",
    "Total current assets",
    "Total assets",
    "Share capital",
    "Share premium",
    "Treasury shares",
    "Dividend reserve",
    "Hedging surplus (deficit)",
    "Foreign currency translation reserve",
    "Post-retirement defined benefit plan reserve",
    "Retained earnings",
    "Total equity",
    "Non-current interest-bearing debt",
    "Non-current lease liabilities",
    "Deferred taxation liabilities",
    "Post-retirement defined benefit plan",
    "Total non-current liabilities",
    "Current interest-bearing debt",
    "Trade and other payables",
    "Contract liabilities",
    "Current lease liabilities",
    "Taxation payables",
    "Total current liabilities",
    "Total liabilities",
    "Total equity and liabilities"
  ),
  Section = c(
    rep("Non-current assets", 6),
    "Non-current assets",
    rep("Current assets", 6),
    "Current assets",
    "Assets",
    rep("Equity", 8),
    "Equity",
    rep("Non-current liabilities", 4),
    "Non-current liabilities",
    rep("Current liabilities", 5),
    "Current liabilities",
    "Liabilities",
    "Equity and liabilities"
  ),
  FY2025 = c(
    6524, 10940, 11747, 368, 301, 1468,
    31348,
    14293, 8936, 1437, 419, 3, 3228,
    28316,
    59664,
    4, 7905, -865, 761, 12, 1354, 40, 16398,
    25609,
    7662, 9134, 1138, 216,
    18150,
    2372, 8718, 382, 4229, 204,
    15905,
    34055,
    59664
  ),
  FY2024 = c(
    5923, 10259, 10811, 138, 253, 1458,
    28842,
    11560, 8325, 1388, 241, 31, 3775,
    25320,
    54162,
    4, 7905, -700, 662, -26, 1755, 40, 14501,
    24141,
    5953, 8303, 1115, 202,
    15573,
    2717, 7454, 366, 3836, 75,
    14448,
    30021,
    54162
  ),
  stringsAsFactors = FALSE
)

financial_position <- financial_position %>%
  mutate(
    Item = recode(
      Item,
      "Total equity" =
        "Equity attributable to equity holders of The Foschini Group Limited",
      "Non-current interest-bearing debt" =
        "Interest-bearing debt (non-current)",
      "Current interest-bearing debt" =
        "Interest-bearing debt (current)"
    ),
    Change_Rm = FY2025 - FY2024,
    Change_pct = if_else(
      FY2024 == 0,
      NA_real_,
      (Change_Rm / abs(FY2024)) * 100
    )
  ) %>%
  mutate(
    Change_Rm = round(Change_Rm, 2),
    Change_pct = round(Change_pct, 2)
  )

# Accounting equation validation
get_value <- function(data, year, item_name) {
  value <- data[[year]][data$Item == item_name]
  if (length(value) != 1) {
    stop("Expected exactly one row for: ", item_name)
  }
  value
}

assets_2025 <- get_value(financial_position, "FY2025", "Total assets")
assets_2024 <- get_value(financial_position, "FY2024", "Total assets")
equity_2025 <- get_value(
  financial_position, "FY2025",
  "Equity attributable to equity holders of The Foschini Group Limited"
)
equity_2024 <- get_value(
  financial_position, "FY2024",
  "Equity attributable to equity holders of The Foschini Group Limited"
)
liabilities_2025 <- get_value(financial_position, "FY2025", "Total liabilities")
liabilities_2024 <- get_value(financial_position, "FY2024", "Total liabilities")

accounting_equation_check <- data.frame(
  Year = c("FY2025", "FY2024"),
  Total_Assets = c(assets_2025, assets_2024),
  Equity_Plus_Liabilities = c(
    equity_2025 + liabilities_2025,
    equity_2024 + liabilities_2024
  )
) %>%
  mutate(Difference = Total_Assets - Equity_Plus_Liabilities)

print(accounting_equation_check)

# Component subtotal checks
subtotal_checks <- data.frame(
  Check = c(
    "FY2025 non-current assets",
    "FY2024 non-current assets",
    "FY2025 current assets",
    "FY2024 current assets",
    "FY2025 equity components",
    "FY2024 equity components",
    "FY2025 non-current liabilities",
    "FY2024 non-current liabilities",
    "FY2025 current liabilities",
    "FY2024 current liabilities"
  ),
  Calculated_Rm = c(
    sum(financial_position$FY2025[1:6]),
    sum(financial_position$FY2024[1:6]),
    sum(financial_position$FY2025[8:13]),
    sum(financial_position$FY2024[8:13]),
    sum(financial_position$FY2025[16:23]),
    sum(financial_position$FY2024[16:23]),
    sum(financial_position$FY2025[25:28]),
    sum(financial_position$FY2024[25:28]),
    sum(financial_position$FY2025[30:34]),
    sum(financial_position$FY2024[30:34])
  )
)
print(subtotal_checks)

# Common-size analysis as a percentage of total assets.
financial_position <- financial_position %>%
  mutate(
    FY2025_Common_Size = round((FY2025 / assets_2025) * 100, 2),
    FY2024_Common_Size = round((FY2024 / assets_2024) * 100, 2)
  )

# -------------------------------------------------------------------------
# 3. Liquidity and capital structure ratios
# -------------------------------------------------------------------------

current_assets_2025 <- get_value(financial_position, "FY2025", "Total current assets")
current_assets_2024 <- get_value(financial_position, "FY2024", "Total current assets")
current_liabilities_2025 <- get_value(
  financial_position, "FY2025", "Total current liabilities"
)
current_liabilities_2024 <- get_value(
  financial_position, "FY2024", "Total current liabilities"
)
inventory_2025 <- get_value(financial_position, "FY2025", "Inventory")
inventory_2024 <- get_value(financial_position, "FY2024", "Inventory")

# Total liabilities divided by equity is labelled liabilities-to-equity,
# not debt-to-equity, because total liabilities include more than borrowings.
key_ratios <- data.frame(
  Ratio = c(
    "Current ratio",
    "Quick ratio",
    "Liabilities-to-equity",
    "Liabilities-to-assets"
  ),
  FY2025 = c(
    current_assets_2025 / current_liabilities_2025,
    (current_assets_2025 - inventory_2025) / current_liabilities_2025,
    liabilities_2025 / equity_2025,
    liabilities_2025 / assets_2025
  ),
  FY2024 = c(
    current_assets_2024 / current_liabilities_2024,
    (current_assets_2024 - inventory_2024) / current_liabilities_2024,
    liabilities_2024 / equity_2024,
    liabilities_2024 / assets_2024
  )
) %>%
  mutate(
    FY2025 = round(FY2025, 2),
    FY2024 = round(FY2024, 2)
  )

print(key_ratios)

# -------------------------------------------------------------------------
# 4. White Stuff acquisition and purchase price allocation
# -------------------------------------------------------------------------

white_stuff <- data.frame(
  Item = c(
    "Purchase consideration",
    "Identifiable net assets",
    "Goodwill",
    "Brand intangible asset",
    "Net cash outflow"
  ),
  Amount_Rm = c(1179, 745, 434, 518, 1038)
)

calculated_goodwill <- 1179 - 745
goodwill_check <- data.frame(
  Calculated_Goodwill_Rm = calculated_goodwill,
  Reported_Goodwill_Rm = 434,
  Difference_Rm = calculated_goodwill - 434
)

print(white_stuff)
print(goodwill_check)

white_stuff_ppa <- data.frame(
  Item = c(
    "Property, plant and equipment and software",
    "Intangible assets",
    "Right-of-use assets",
    "Deferred taxation assets",
    "Inventory",
    "Other receivables and prepayments",
    "Concession receivables",
    "Cash and cash equivalents",
    "Lease liabilities",
    "Deferred taxation liabilities",
    "Trade and other payables",
    "Taxation payable"
  ),
  Category = c(
    rep("Non-current assets", 4),
    rep("Current assets", 4),
    rep("Non-current liabilities", 2),
    rep("Current liabilities", 2)
  ),
  Amount_Rm = c(
    250, 518, 399, 114,
    567, 89, 139, 89,
    407, 118, 871, 24
  )
)

ppa_totals <- white_stuff_ppa %>%
  group_by(Category) %>%
  summarise(Total_Rm = sum(Amount_Rm), .groups = "drop")

total_assets_acquired <- sum(
  ppa_totals$Total_Rm[
    ppa_totals$Category %in% c("Non-current assets", "Current assets")
  ]
)
total_liabilities_assumed <- sum(
  ppa_totals$Total_Rm[
    ppa_totals$Category %in% c(
      "Non-current liabilities", "Current liabilities"
    )
  ]
)
net_identifiable_assets <- total_assets_acquired - total_liabilities_assumed

cat("Total assets acquired:", total_assets_acquired, "Rm\n")
cat("Total liabilities assumed:", total_liabilities_assumed, "Rm\n")
cat("Net identifiable assets:", net_identifiable_assets, "Rm\n")

# -------------------------------------------------------------------------
# 5. TFG London impairment assumptions and sensitivity scenarios
# -------------------------------------------------------------------------

tfg_london_assumptions <- data.frame(
  Assumption = c(
    "Retail turnover growth",
    "Gross margin",
    "Pre-tax discount rate",
    "Brand pre-tax discount rate",
    "Long-term growth rate",
    "Royalty rate"
  ),
  FY2025_Low = c(1.1, 71.6, 12.6, 14.1, 2.0, 3.5),
  FY2025_High = c(1.5, 72.0, 12.6, 14.1, 2.0, 3.5),
  FY2024_Low = c(0.0, 71.4, 14.2, 14.2, 2.0, 3.4),
  FY2024_High = c(3.5, 72.3, 14.2, 14.2, 2.0, 3.4)
)

sensitivity_analysis <- data.frame(
  Scenario = c(
    "Base case",
    "WACC increases by 0.5 percentage points",
    "Royalty rate decreases by 0.5 percentage points"
  ),
  WACC = c(12.6, 13.1, 12.6),
  Brand_Discount_Rate = c(14.1, 14.1, 14.1),
  Royalty_Rate = c(3.5, 3.5, 3.0)
) %>%
  mutate(
    WACC_Change = WACC - 12.6,
    Royalty_Change = Royalty_Rate - 3.5
  )

print(tfg_london_assumptions)
print(sensitivity_analysis)

# Note: this table records scenario inputs only. It does not independently
# calculate recoverable amounts, valuation headroom or impairment losses.
# Do not conclude that a scenario does or does not cause impairment unless
# the underlying valuation model and the annual-report disclosure support it.

# -------------------------------------------------------------------------
# 6. Export datasets for Tableau
# -------------------------------------------------------------------------

tableau_dir <- file.path(getwd(), "data", "processed")
dir.create(tableau_dir, recursive = TRUE, showWarnings = FALSE)

write.csv(
  financial_position,
  file.path(tableau_dir, "financial_position.csv"),
  row.names = FALSE,
  na = ""
)
write.csv(
  key_ratios,
  file.path(tableau_dir, "key_financial_ratios.csv"),
  row.names = FALSE,
  na = ""
)
write.csv(
  white_stuff_ppa,
  file.path(tableau_dir, "white_stuff_ppa.csv"),
  row.names = FALSE,
  na = ""
)
write.csv(
  tfg_london_assumptions,
  file.path(tableau_dir, "tfg_london_assumptions.csv"),
  row.names = FALSE,
  na = ""
)
write.csv(
  sensitivity_analysis,
  file.path(tableau_dir, "sensitivity_analysis.csv"),
  row.names = FALSE,
  na = ""
)

cat("\nExported Tableau datasets:\n")
print(list.files(tableau_dir))

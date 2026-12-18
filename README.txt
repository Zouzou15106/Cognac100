The Illusion of Returns in Collectible Markets: Evidence from Cognac — replication script

Script
  cognac100_full.R (version 3.0, 17 December 2026). Runs in about 3 to 5 minutes.
  Run from the folder that contains it:  Rscript cognac100_full.R   (or setwd() to that folder, then source it)
  R packages (CRAN): readxl, openxlsx, Matrix, sandwich, mclust, quadprog

Input files (folder data/)
  Cognac_base_finale_v1_3_data.xlsx    cleaned transaction base, sheet "Data" (20,771 usable lots), unchanged since 2.5
  Benchmarks_2006_2026_v3.xlsx         benchmark series (replaces Benchmarks_2006_2026_final.xlsx)
                                         sheet Monthly: collectibles, gold, MSCI World Net Return (EUR), S&P 500 Total Return
                                           (USD), FTSE EuroBIG (EUR), MSCI World and S&P 500 price indices, Bitcoin, housing
                                         sheet Daily_TR: daily total-return series used to build the 60/40 portfolio
                                         sheet Quarterly, plus Series, Notes and audit sheets
  fred_EXUSEU.txt                       FRED EXUSEU, USD per EUR
  fred_EXUSUK.txt                       FRED EXUSUK, USD per GBP
  fred_IR3TIB01EZM156N.txt              FRED IR3TIB01EZM156N, euro-area three-month rate
  fred_HICP_EA.txt                      FRED CP0000EZ19M086NEST, euro-area HICP
  The FRED series were downloaded on 14 November 2026.

Licensed series
  The total-return series come from an LSEG Workspace extraction of 16 December 2026:
    MSCI World Net Return EUR (MSCI 990100, LSEG .dMIWO00000NEU), S&P 500 Total Return (.SPXTR),
    FTSE EuroBIG Total Return EUR (.FTEBIGEURT).
  They are licensed. In a public repository, leave their columns empty and document these codes, so that users
  re-extract them; the script reads them from the Monthly and Daily_TR sheets.

What changed since version 2.5
  Equities in total return; euro bonds (FTSE EuroBIG) and a 60/40 portfolio (60% MSCI World Net, 40% FTSE EuroBIG,
  valued daily, rebalanced at each month end); price indices kept for robustness.
  Spanning test on equities, bonds and gold, with the Kan and Zhou (2012) step-down decomposition.
  Minimum-variance and tangency portfolios without short sales (quadprog), their block bootstrap and the efficient
  frontiers of Figure 6.
  Tests of the gaps between price strata and between the unweighted and value-weighted Cognac 100 (transaction,
  block and two-level bootstraps).
  Basket ranked on 2006-2018 sales and estimated on 2019-2026 sales only (real-time basket).
  Cascade from the long-run trend to the net real return (Figure 5).
  Implied emotional yield, simplified version of Dimson, Pukthuanthong and Vorsatz (2026) (Table 8).
  "Cognac 100, equal-weighted" renamed "Cognac 100, unweighted".

Outputs (folder out/, created by the script)
  One CSV file per exhibit (Tables 4-8, Figures 1-6, Online Appendix Tables A1-A3, B1-B3, C1, E2, F1-F8, and the
  new files G1 to G7) and the supplementary workbook cognac100_supplementary.xlsx, whose README sheet describes every
  file. File names follow the script's numbering, which can differ from the appendix numbering (Table F7 of the
  appendix is F8_longrun_start_dates.csv; Table F8 combines T6b_spanning_decomposition.csv and G5_portfolio_bootstrap.csv;
  Table 8 of the paper is G4_implied_emotional_yield.csv). Figures fig1 to fig6 as PNG (Figures 1 and 2 of the manuscript are native Word charts built from Fig1_data
  and Fig2_data).
  Random seeds are set immediately before each bootstrap (2026, 2027, 2028, 20261114-20261116, 20261216).

Not produced by the script
  Tables 1 and 2 (data audit and price distribution) and Table E1 (ambiguities in lot descriptions) come from the
  data audit; its change log, override file and product dictionary are available on request.

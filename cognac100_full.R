## =====================================================================================
## Cognac 100 / Heritage 100 — indices, hedonic models, risk-return, inference, robustness
## Replication script, version 3.0 (17 December 2026)
## One script, from the base to every exhibit of the paper:
##   1. data, baskets, time-product dummy indices     1b. hedonic models
##   2. benchmarks in EUR (total return), 60/40 portfolio, risk-free rate, HICP   3. risk-return indicators
##   4. benchmark dating, K50 window, ex-ante selection and strata
##   5. inference: HC1 s.e., bootstrap bands, full-chain and two-level bootstrap, time-varying effects, gap tests
##   6. long run, real and net returns, comparison indices, data robustness, number of strata, cascade, implied emotional yield
##   8. manuscript tables, appendix C, quarterly seasonality, portfolios   9. figures 1-6
##  10. export: one CSV per exhibit + supplementary workbook (out/)
## Main changes since 2.5: equity benchmarks in total return (MSCI World Net Return in EUR, S&P 500 Total Return), euro bonds
##   (FTSE EuroBIG) and a 60/40 portfolio; spanning on equities, bonds and gold; long-only portfolios and efficient frontiers;
##   bootstrap tests of the gaps between price strata and between weightings; basket ranked on 2006-2018 sales followed over
##   2019-2026; cascade from the long-run trend to the net real return; implied emotional yield (Dimson, Pukthuanthong and
##   Vorsatz 2026, simplified); 'equal-weighted' renamed 'unweighted'; value-weighted index with weights fixed on 2015-2016 sales
##   (Table F1); Figure 6 shows every cognac measure.
## Inputs (folder data/): Cognac_base_finale_v1_3_data.xlsx, Benchmarks_2006_2026_v3.xlsx (sheets Monthly, Daily_TR, Quarterly),
##   fred_EXUSEU.txt, fred_EXUSUK.txt, fred_IR3TIB01EZM156N.txt, fred_HICP_EA.txt (FRED, downloaded 14 Nov 2026).
##   Total-return series: LSEG Workspace extraction of 16 Dec 2026 (MSCI 990100 Net EUR .dMIWO00000NEU, S&P 500 TR .SPXTR,
##   FTSE EuroBIG TR .FTEBIGEURT); they are licensed and must be re-extracted rather than redistributed.
## Random seeds are set immediately before each bootstrap (2026, 2027, 2028, 20261114-20261116, 20261216).
## Packages (CRAN): readxl, openxlsx, Matrix, sandwich, mclust, quadprog
## =====================================================================================
suppressPackageStartupMessages({ library(readxl); library(openxlsx); library(Matrix); library(sandwich); library(mclust); library(quadprog) })
dir.create("out", showWarnings = FALSE)
DATA_FILE <- "data/Cognac_base_finale_v1_3_data.xlsx"
OLD_ERA   <- "<1960"                                    # bottling-period class assigned to the heritage market

t0 <- Sys.time()

## -------------------------------------------------------------------------------------
## 1. Data and periods
## -------------------------------------------------------------------------------------
D <- as.data.frame(read_excel(DATA_FILE, sheet = "Data", guess_max = 1e5))
KEEP <- c("ID", "Sale Date", "Auction house", "Country", "Auction type", "Currency", "premium_pct", "Price realized (euro)", "hammer_net", "N_bouteilles", "Volume_inferred", "L'agent identifiant", "Agent_type", "Cru", "Grade_officiel_converti",
          "Vintage", "Millesime", "Phylox", "Single_cask", "Brut_de_fut", "Cuvee", "Cuvee_prestige", "Edition_speciale",
          "Forme", "Niveau_classe_desc", "et_loss", "Etiquette_nb_defauts", "Emb_original", "Canal", "Volume_cl_corr",
          "Famille", "Epoque_classe", "Epoque_bouteille", "Cle_produit", "Prix_bouteille_eur", "Panier_indice", "Strate_prix_C100")
D <- D[D$Prix_bouteille_eur > 0, KEEP]
AG <- "L'agent identifiant"
names(D)[names(D) == AG] <- "agent_id"
names(D)[names(D) == "Auction house"] <- "auction_house"
# sale conditions: country (England and Scotland = United Kingdom) and format (live / online)
D$country <- ifelse(D$Country %in% c("England", "Scotland"), "United Kingdom", D$Country)
D$format  <- D$`Auction type`
# within-house sale conditions: country and format effects are identified only within auction houses that sell in
# several countries or in both formats (the auction-house effect absorbs them elsewhere); reference: UK, online
MC <- names(which(tapply(D$country, D$auction_house, function(x) length(unique(x))) > 1))
MF <- names(which(tapply(D$format,  D$auction_house, function(x) length(unique(x))) > 1))
D$cty_w  <- ifelse(D$auction_house %in% MC & D$country != "United Kingdom", D$country, "none")
D$live_w <- as.integer(D$auction_house %in% MF & D$format == "Live")
cat("Multi-country houses:", MC, "| multi-format houses:", MF, "\n")
D$date <- as.Date(D$`Sale Date`)
yr <- as.integer(format(D$date, "%Y")); mo <- as.integer(format(D$date, "%m"))
D$perS <- paste0(yr, "S", ifelse(mo > 6, 2, 1))
D$perQ <- ifelse(yr < 2015, D$perS, paste0(yr, "Q", (mo - 1) %/% 3 + 1))
D$lp   <- log(D$Prix_bouteille_eur / D$Volume_cl_corr * 100)      # log price per litre
D$lvol <- log(D$Volume_cl_corr)
## Vintage flags on liquid-market lots (Core and Prestige families bottled from 1960) are house or cuvée years read as
## vintages (Frapin Cuvée 1888, Rémy Martin Centaure Cristal, Hine Homage, Louis XIII...): reset (checked by the author)
fix_v <- D$Famille %in% c("Core", "Prestige") & D$Epoque_classe != OLD_ERA & D$Vintage %in% 1
D$Vintage[fix_v] <- 0; D$Millesime[fix_v] <- NA
fix_g <- D$Famille %in% c("Core", "Prestige") & D$Epoque_classe != OLD_ERA & D$Grade_officiel_converti %in% "non grade - millesime"
D$Grade_officiel_converti[fix_g] <- "non grade"                 # 'ungraded vintage' grade on the same liquid-market lots
cat("Vintage flag reset on", sum(fix_v), "liquid-market lots; vintage grade reset on", sum(fix_g), "\n")

# chronological order of period labels ("2014S2" < "2015Q1")
per_order <- function(p) {
  p <- unique(p)
  p[order(as.integer(substr(p, 1, 4)), substr(p, 5, 5), as.integer(substr(p, 6, 6)), method = "radix")]
}
srt <- function(x) sort(unique(x), method = "radix")             # code-point order (as in Python)

## -------------------------------------------------------------------------------------
## 2. Time–product dummy estimator (sparse normal equations)
## -------------------------------------------------------------------------------------
dummies <- function(f, drop_first = FALSE) {
  M <- sparseMatrix(i = seq_along(f), j = as.integer(f), x = 1, dims = c(length(f), nlevels(f)))
  if (drop_first) M[, -1, drop = FALSE] else M
}
sale_X <- function(d, full = TRUE) {                  # auction house (first level dropped) + within-house country and live
  X <- dummies(factor(d$auction_house, levels = srt(d$auction_house)), TRUE)
  if (!full) return(X)                                  # auction-house effects only (robustness)
  cl <- setdiff(srt(d$cty_w), "none")
  if (length(cl)) X <- cbind(X, sparseMatrix(i = which(d$cty_w %in% cl), j = match(d$cty_w[d$cty_w %in% cl], cl), x = 1,
                                             dims = c(nrow(d), length(cl))))
  if (any(d$live_w == 1)) X <- cbind(X, Matrix(d$live_w, ncol = 1, sparse = TRUE))
  X
}
tpd <- function(d, per, w = NULL, house = TRUE) {
  pers <- per_order(d[[per]])
  P <- dummies(factor(d$Cle_produit, levels = srt(d$Cle_produit)))
  X <- cbind(P, Matrix(d$lvol - mean(d$lvol), ncol = 1, sparse = TRUE),          # products, volume, periods,
             dummies(factor(d[[per]], levels = pers), TRUE))                     # then sale conditions
  if (!isFALSE(house)) X <- cbind(X, sale_X(d, full = !identical(house, "only")))
  y <- d$lp
  if (!is.null(w)) { s <- sqrt(w); X <- Diagonal(x = s) %*% X; y <- y * s }
  XtX <- forceSymmetric(crossprod(X)); Xty <- crossprod(X, y)
  b <- tryCatch(as.numeric(solve(XtX, Xty)),
                error = function(e) {                    # aliased columns (sale conditions or empty houses in small samples):
                  Xd <- as.matrix(X); q <- qr(Xd)       # pivoted QR drops the later, dependent columns
                  keep <- sort(q$pivot[seq_len(q$rank)]); bb <- rep(0, ncol(Xd))
                  bb[keep] <- qr.coef(qr(Xd[, keep, drop = FALSE]), y); bb })
  g <- c(0, b[ncol(P) + 1 + seq_len(length(pers) - 1)])
  setNames(100 * exp(g), pers)
}
run <- function(keys, per, vw = FALSE, house = TRUE, data = D) {
  d <- data[data$Cle_produit %in% keys, ]
  w <- if (vw) ave(d$Prix_bouteille_eur, d$Cle_produit, FUN = mean) else NULL   # key total weight = key value
  tpd(d, per, w, house)
}
rank_keys <- function(d, per) {
  n <- table(d$Cle_produit)
  nper <- tapply(d[[per]], d$Cle_produit, function(x) length(unique(x)))
  k <- names(n); nper <- as.integer(nper[k]); n <- as.integer(n)
  o <- order(-nper, -n, k, method = "radix")
  data.frame(Cle_produit = k[o], n_ventes = n[o], n_periodes = nper[o], stringsAsFactors = FALSE)
}

## -------------------------------------------------------------------------------------
## 3. Baskets
## -------------------------------------------------------------------------------------
elig <- D[D$agent_id != "Unknown" & !D$Famille %in% c("Residual", "Exclude", "Heritage") &
          D$Epoque_classe != OLD_ERA &
          !grepl("(*UCP)\\| (?:Other edition|\\w+ unspecified) \\|", D$Cle_produit, perl = TRUE), ]
RK  <- rank_keys(elig, "perQ")                     # ranking on semesters < 2015, quarters from 2015
B   <- RK$Cle_produit[1:100]
Hk  <- D[(D$Famille == "Heritage" | D$Epoque_classe == OLD_ERA) & D$agent_id != "Unknown", ]
RKH <- rank_keys(Hk, "perS")
HB  <- RKH$Cle_produit[1:100]

chk_C <- setequal(B,  unique(D$Cle_produit[D$Panier_indice %in% "Cognac 100"]))
chk_H <- setequal(HB, unique(D$Cle_produit[D$Panier_indice %in% "Heritage 100"]))
cat("Cognac 100 basket identical to Panier_indice:", chk_C, "\n")
cat("Heritage 100 basket identical to Panier_indice:", chk_H, "\n")

## Price strata of the Cognac 100 (Section 4.2): Gaussian mixture on the log median price per litre of each product in
## 2015-2016 (first year sold from 2015 if not sold then); number of components and variance model chosen by BIC (mclust).
pl <- D$Prix_bouteille_eur / D$Volume_cl_corr * 100
med_ante <- sapply(B, function(k) { i <- D$Cle_produit == k; j <- i & yr %in% 2015:2016
  if (sum(j) >= 1) median(pl[j]) else median(pl[i & yr == min(yr[i & yr >= 2015])]) })
med_full <- sapply(B, function(k) median(pl[D$Cle_produit == k]))
mix_lab <- function(m, med) { lab <- match(m$classification, order(tapply(med, m$classification, median))); names(lab) <- B; lab }
gm_base  <- Mclust(log(med_ante), G = 1:6, verbose = FALSE)
lab_base <- mix_lab(gm_base, med_ante)
rg <- tapply(med_ante, lab_base, range); G_S <- length(rg)
SLAB <- sapply(seq_len(G_S), function(s) sprintf("A%d (%s EUR/l)", s - 1,
  if (s == 1) paste("<=", round(rg[[s]][2])) else if (s == G_S) paste(">=", round(rg[[s]][1])) else paste0(round(rg[[s]][1]), "-", round(rg[[s]][2]))))
strate <- setNames(SLAB[lab_base], B)
cat("Price strata:", gm_base$modelName, "model,", G_S, "components:", paste(SLAB, table(lab_base), collapse = "; "), "\n")

## -------------------------------------------------------------------------------------
## 4. Indices (semi-annual = main frequency; quarterly from 2015 in parallel)
## -------------------------------------------------------------------------------------
rebase <- function(s, base) s / mean(s[intersect(base, names(s))]) * 100
build <- function(per, base) {
  out <- list()
  c100 <- run(B, per)
  out[["Cognac 100 (EW)"]] <- c100
  out[["Cognac 100 (VW)"]] <- run(B, per, vw = TRUE)
  labs <- sort(unique(strate))
  for (s in labs) out[[s]] <- run(B[strate == s], per)
  out[["Heritage 100"]] <- run(HB, per, data = Hk)
  pers <- per_order(D[[per]])
  S <- sapply(out, function(s) rebase(s, base)[pers]); rownames(S) <- pers
  # composites of the price strata (from 2015, last value carried forward in empty periods)
  post <- pers[as.integer(substr(pers, 1, 4)) >= 2015]
  L <- log(S[post, labs, drop = FALSE] / 100)
  for (j in seq_along(labs)) for (i in seq_len(nrow(L))[-1]) if (is.na(L[i, j])) L[i, j] <- L[i - 1, j]
  b1516 <- D[D$Cle_produit %in% B & format(D$date, "%Y") %in% c("2015", "2016"), ]
  v <- tapply(b1516$Prix_bouteille_eur, strate[b1516$Cle_produit], sum)[labs]
  W <- list(egal = rep(1 / length(labs), length(labs)),
            nb_cles = as.numeric(table(strate)[labs]) / length(B),
            valeur = as.numeric(v / sum(v)))
  for (nm in names(W)) {
    comp <- rep(NA_real_, length(pers)); names(comp) <- pers
    comp[post] <- 100 * exp(L %*% W[[nm]]); comp <- rebase(comp, base)
    S <- cbind(S, comp); colnames(S)[ncol(S)] <- paste("A composite", nm)
  }
  list(S = S, W = W)
}
IS <- build("perS", c("2016S1", "2016S2"))
IQ <- build("perQ", paste0("2016Q", 1:4))
## ---- 4b. Basket size (Appendix Table B1, precision columns): baskets of the N most traded products, 2015S1-2026S1
post15 <- function(x) x[as.integer(substr(names(x), 1, 4)) >= 2015 & !is.na(x)]
b1_met <- function(ix, ref) {
  x <- post15(ix); r <- diff(log(x)); t <- seq_along(x) / 2
  c(vol = 100 * sd(r) * sqrt(2), corr = cor(r, diff(log(post15(ref)[names(x)]))), trend = 100 * unname(coef(lm(log(x) ~ t))[2]))
}
B1P <- do.call(rbind, lapply(list(list("liquid", RK, D, c(25, 50, 75, 100, 125, 150, 200, 300)),
                                  list("heritage", RKH, Hk, c(50, 75, 100, 125, 150, 200))), function(z) {
  I <- lapply(z[[4]], function(n) run(z[[2]]$Cle_produit[1:n], "perS", data = z[[3]])); names(I) <- z[[4]]
  data.frame(market = z[[1]], N = z[[4]], t(sapply(I, b1_met, ref = I[["100"]])), row.names = NULL)
}))
## =====================================================================================
## 1b. Hedonic models (script v1.1, section 5): full base, liquid (Core + Prestige),
##     heritage (Heritage family or bottled before 1960); OLS with HC1 errors and FGLS
## =====================================================================================
lump <- function(s, k) { s[is.na(s)] <- "Autre"; tb <- table(s); s[s %in% names(tb)[tb < k]] <- "Autre"; s }
U <- D
U$agent  <- lump(U$agent_id, 10)
U$house  <- lump(U$auction_house, 10)
U$cuvee  <- lump(ifelse(is.na(U$Cuvee), "none", U$Cuvee), 20)
U$grade  <- ifelse(is.na(U$Grade_officiel_converti), "non grade", U$Grade_officiel_converti)
U$Cru    <- ifelse(is.na(U$Cru), "Unavailable", U$Cru)
U$Forme  <- ifelse(is.na(U$Forme), "bouteille", U$Forme)
mil      <- suppressWarnings(as.numeric(U$Millesime))
U$vint   <- as.integer(U$Vintage == 1 & !is.na(mil))
U$lage   <- ifelse(U$vint == 1, log(pmax(as.integer(format(U$date, "%Y")) - mil, 1)), 0)
nv <- gsub("[-/]", " ", trimws(tolower(U$Niveau_classe_desc)))
U$niveau <- ifelse(is.na(U$Niveau_classe_desc), "none",
            ifelse(grepl("neck", nv), "neck",
            ifelse(grepl("\\b(mid|low|base)\\b", nv, perl = TRUE), "low",
            ifelse(grepl("\\b(top|high|upper)\\b", nv, perl = TRUE), "high", "low"))))
U$canal  <- ifelse(U$Canal %in% "retail", "retail", "duty/export")
U$agtype <- lump(U$Agent_type, 20)
U$seg    <- ifelse(U$Famille == "Heritage" | U$Epoque_classe == OLD_ERA, "heritage",
            ifelse(U$Famille %in% c("Core", "Prestige"), "liquid", "other"))
U <- U[order(U$date, U$ID), ]                            # chronological order, then lot ID (Durbin–Watson)

REF <- list(grade = "non grade", cuvee = "none", Cru = "Unavailable", Epoque_classe = "current/unstated",
            Forme = "bouteille", niveau = "none", canal = "retail", agtype = "maison",
            country = "United Kingdom", format = "Online")
RHS <- paste("agent + house + grade + cuvee + Cuvee_prestige + Edition_speciale + Single_cask + Brut_de_fut",
             "+ vint + lage + Phylox + Cru + Epoque_classe + lvol + Forme + niveau + Etiquette_nb_defauts",
             "+ et_loss + Emb_original + canal + agtype + country + format")
prep <- function(d) {
  for (v in c("agent", "house", "seg")) d[[v]] <- factor(d[[v]], levels = srt(d[[v]]))
  for (v in names(REF)) if (!REF[[v]] %in% d[[v]]) stop("reference level ", REF[[v]], " absent for ", v)
  for (v in names(REF)) d[[v]] <- relevel(factor(d[[v]], levels = srt(d[[v]])), REF[[v]])
  d$perS <- factor(d$perS, levels = per_order(d$perS)); d$perQ <- factor(d$perQ, levels = per_order(d$perQ))
  d
}
mom <- function(e) { m <- e - mean(e); m2 <- mean(m^2)
  c(skew = mean(m^3) / m2^1.5, kurt = mean(m^4) / m2^2 - 3) }
bp_koenker <- function(e, X) { u <- e^2; f <- lm.fit(X, u); n <- length(u)
  r2 <- 1 - sum(f$residuals^2) / sum((u - mean(u))^2); lm <- n * r2
  df <- f$rank - 1; c(LM = lm, p = pchisq(lm, df, lower.tail = FALSE)) }
diagnostics <- function(m, e, X) {
  s <- summary(m); mm <- mom(e); bp <- bp_koenker(e, X); n <- length(e)
  c(N = n, adj_R2 = s$adj.r.squared, Durbin_Watson = sum(diff(e)^2) / sum(e^2),
    Breusch_Pagan_LM = unname(bp["LM"]), BP_p = unname(bp["p"]),
    resid_skewness = unname(mm["skew"]), resid_excess_kurtosis = unname(mm["kurt"]),
    Jarque_Bera = n / 6 * (mm[["skew"]]^2 + mm[["kurt"]]^2 / 4))
}
hed_index <- function(m, per, levs) {
  g <- c(0, coef(m)[paste0(per, levs[-1])]); setNames(100 * exp(g), levs)
}

samples <- list("Full base" = U, "Liquid" = U[U$seg == "liquid", ], "Heritage" = U[U$seg == "heritage", ])
HIS <- list(); HIQ <- list(); DIAG <- list(); COEF <- list()
for (nm in names(samples)) {
  d <- prep(samples[[nm]])
  fS <- as.formula(paste("lp ~ perS +", RHS)); fQ <- as.formula(paste("lp ~ perQ +", RHS))
  o <- lm(fS, d)
  X <- model.matrix(o)
  d$le2 <- log(residuals(o)^2 + 1e-8); d$fit <- fitted(o)
  vf <- lm(as.formula(paste("le2 ~", if (nlevels(droplevels(d$seg)) > 1) "seg +" else "",
                            "fit + I(fit^2) + Epoque_classe + house + perS")), d)
  d$w <- 1 / exp(fitted(vf))
  g <- lm(fS, d, weights = w)
  oQ <- lm(fQ, d); gQ <- lm(fQ, d, weights = w)         # quarterly: same FGLS weights
  HIS[[paste(nm, "OLS")]]  <- hed_index(o,  "perS", levels(d$perS))
  HIS[[paste(nm, "FGLS")]] <- hed_index(g,  "perS", levels(d$perS))
  HIQ[[paste(nm, "OLS")]]  <- hed_index(oQ, "perQ", levels(d$perQ))
  HIQ[[paste(nm, "FGLS")]] <- hed_index(gQ, "perQ", levels(d$perQ))
  DIAG[[paste(nm, "OLS")]]  <- diagnostics(o, residuals(o), X)
  DIAG[[paste(nm, "FGLS")]] <- diagnostics(g, sqrt(d$w) * residuals(g), X)
  ok <- !is.na(coef(o))
  se_o <- rep(NA_real_, length(ok)); se_o[ok] <- sqrt(diag(vcovHC(o, type = "HC1")))
  sg <- coef(summary(g))
  COEF[[nm]] <- data.frame(term = names(coef(o)),
                           OLS_b = coef(o), OLS_se_HC1 = se_o, OLS_p = 2 * pt(-abs(coef(o) / se_o), o$df.residual),
                           FGLS_b = coef(g), FGLS_se = sg[match(names(coef(g)), rownames(sg)), 2],
                           FGLS_p = sg[match(names(coef(g)), rownames(sg)), 4], row.names = NULL)
  cat("Hedonic", nm, "done\n")
}
to_mat <- function(L, base) {
  pers <- per_order(unlist(lapply(L, names)))
  M <- sapply(L, function(s) rebase(s[pers], base)); rownames(M) <- pers; M
}
HS <- to_mat(HIS, c("2016S1", "2016S2")); HQ <- to_mat(HIQ, paste0("2016Q", 1:4))

## =====================================================================================
## 2. Benchmarks in euros, semi-annual (and quarterly) aggregation
##    convention "mean": mean of the monthly values of the period (baseline of v5.2)
##    convention "end" : value at the end of the period, approximated from monthly means
##                       by the midpoint of the last month of the period and the next month
## =====================================================================================
BENCH_FILE <- "data/Benchmarks_2006_2026_v3.xlsx"
rd_fred <- function(f) { x <- read.table(f, col.names = c("d", "v")); setNames(x$v, substr(x$d, 1, 7)) }
EXUSEU <- rd_fred("data/fred_EXUSEU.txt"); EXUSUK <- rd_fred("data/fred_EXUSUK.txt")
EUR3M  <- rd_fred("data/fred_IR3TIB01EZM156N.txt"); HICP <- rd_fred("data/fred_HICP_EA.txt")
BM <- as.data.frame(read_excel(BENCH_FILE, sheet = "Monthly")); rownames(BM) <- BM$month
BQ <- as.data.frame(read_excel(BENCH_FILE, sheet = "Quarterly"))
## 60/40 portfolio: 60% MSCI World Net Return (EUR) and 40% FTSE EuroBIG (EUR), daily values, weights reset at each month end;
## monthly mean of the daily values, as for the other series
DT <- as.data.frame(read_excel(BENCH_FILE, sheet = "Daily_TR")); DT$date <- as.Date(DT$date)
ffill <- function(x) { for (i in seq_along(x)[-1]) if (is.na(x[i])) x[i] <- x[i - 1]; x }
eqd <- ffill(DT$MSCI_NR_EUR); bdd <- ffill(DT$EuroBIG_TR_EUR); mond <- format(DT$date, "%Y-%m")
V6040 <- numeric(length(eqd)); V6040[1] <- 100; base_i <- 1
for (i in seq_along(eqd)[-1]) {
  V6040[i] <- V6040[base_i] * (0.6 * eqd[i] / eqd[base_i] + 0.4 * bdd[i] / bdd[base_i])
  if (i < length(eqd) && mond[i + 1] != mond[i]) base_i <- i              # rebalance on the last trading day of the month
}
BM$P6040 <- unname(tapply(V6040, mond, mean)[BM$month])
months <- BM$month
fx_usd <- EXUSEU[months]                                   # USD per EUR
fx_gbp <- EXUSEU[months] / EXUSUK[months]                  # GBP per EUR
CUR <- c(Wine = "GBP", Whisky = "GBP", K50 = "USD", K500 = "USD", Coins = "USD", Gold = "USD", MSCI = "EUR",
         SP500 = "USD", Bonds = "EUR", P6040 = "EUR", MSCI_price = "USD", SP500_price = "USD", CSNat = "USD", BTC = "USD")
NAMES <- c(Wine = "Fine wine (Liv-ex 1000)", Whisky = "Rare whisky (RW Icon 100)", K50 = "Classic cars (Hagerty K50)",
           K500 = "Classic cars (Hagerty K500)", Coins = "Rare coins (CRCI)", Art = "Art (Artprice Global)", Gold = "Gold",
           MSCI = "MSCI World", SP500 = "S&P 500", Bonds = "Euro bonds (FTSE EuroBIG)", P6040 = "60/40 portfolio",
           MSCI_price = "MSCI World (price index)", SP500_price = "S&P 500 (price index)", CSNat = "US housing (Case-Shiller)", BTC = "Bitcoin")
BOND <- "Euro bonds (FTSE EuroBIG)"
eurM <- sapply(names(CUR), function(c) BM[[c]] / (if (CUR[c] == "USD") fx_usd else if (CUR[c] == "GBP") fx_gbp else 1))
rownames(eurM) <- months
sem_of <- function(m) paste0(substr(m, 1, 4), "S", ifelse(as.integer(substr(m, 6, 7)) > 6, 2, 1))
qtr_of <- function(m) paste0(substr(m, 1, 4), "Q", (as.integer(substr(m, 6, 7)) - 1) %/% 3 + 1)
agg_mean <- function(M, f) { g <- f(rownames(M)); A <- apply(M, 2, function(x) tapply(x, g, function(z) if (all(is.na(z))) NA else mean(z, na.rm = TRUE))); A[per_order(rownames(A)), , drop = FALSE] }
## end-of-period proxy: midpoint between the period's last monthly mean and the next month's mean
## (whisky is already a month-end series: its last month is used as is)
agg_end <- function(M, f) {
  ## per series: last month of the period with data; midpoint with the next month when it exists
  g <- f(rownames(M)); grp <- per_order(unique(g))
  A <- sapply(colnames(M), function(c) {
    x <- M[, c]
    sapply(grp, function(p) {
      i <- which(g == p & !is.na(x)); if (!length(i)) return(NA_real_); i <- max(i)
      if (c == "Whisky" || i == length(x) || is.na(x[i + 1])) x[i] else (x[i] + x[i + 1]) / 2 })
  })
  rownames(A) <- grp; A
}
## the euro conversion must use the same convention as the series (end-of-period FX for end-of-period levels)
fx_end_conv <- function(f) {
  usdM <- BM[, names(CUR)]; rownames(usdM) <- months
  loc_end <- agg_end(as.matrix(usdM), f)
  fxu <- agg_end(cbind(Whisky = fx_usd[months], x = fx_usd[months]), f)[, "x"]   # midpoint FX
  fxg <- agg_end(cbind(Whisky = fx_gbp[months], x = fx_gbp[months]), f)[, "x"]
  fxu_last <- tapply(fx_usd[months], f(months), function(z) tail(z, 1)); fxg_last <- tapply(fx_gbp[months], f(months), function(z) tail(z, 1))
  out <- sapply(names(CUR), function(c) {
    fx <- if (CUR[c] == "USD") fxu else if (CUR[c] == "GBP") fxg else setNames(rep(1, length(fxu)), names(fxu))
    if (c == "Whisky") fx <- fxg_last[rownames(loc_end)]
    loc_end[, c] / fx[rownames(loc_end)] })
  rownames(out) <- rownames(loc_end); out
}
## Art: quarterly index in USD, converted with the quarterly mean FX, then averaged by semester (mean) or last quarter (end)
fxq <- tapply(fx_usd[months], qtr_of(months), mean)
artQ <- setNames(BQ$Art, gsub(" ", "", BQ$qtr)) / fxq[gsub(" ", "", BQ$qtr)]
art_sem_mean <- tapply(artQ, sem_of(paste0(substr(names(artQ), 1, 4), "-", sprintf("%02d", (as.integer(substr(names(artQ), 6, 6)) - 1) * 3 + 1))), mean)
art_sem_end  <- tapply(artQ, sem_of(paste0(substr(names(artQ), 1, 4), "-", sprintf("%02d", (as.integer(substr(names(artQ), 6, 6)) - 1) * 3 + 1))), function(z) tail(z, 1))
build_bench <- function(conv) {
  M <- if (conv == "mean") agg_mean(eurM, sem_of) else fx_end_conv(sem_of)
  M <- cbind(M, Art = (if (conv == "mean") art_sem_mean else art_sem_end)[rownames(M)])
  colnames(M) <- NAMES[colnames(M)]; M
}
BS_mean <- build_bench("mean"); BS_end <- build_bench("end")
## risk-free rate: euro 3-month interbank rate (FRED IR3TIB01EZM156N, % p.a.), semester mean, carried forward after its last observation
rf_m <- EUR3M[months]; for (i in seq_along(rf_m)) if (is.na(rf_m[i]) && i > 1) rf_m[i] <- rf_m[i - 1]
RF_S <- tapply(rf_m, sem_of(months), mean)[per_order(unique(sem_of(months)))] / 100 / 2      # per-semester rate
HICP_S <- tapply(HICP[months], sem_of(months), mean, na.rm = TRUE)[per_order(unique(sem_of(months)))]
## =====================================================================================
## 3. Risk–return indicators (semi-annual, k = 2 periods a year), gross of transaction costs
## =====================================================================================
mom <- function(e) { m <- e - mean(e); m2 <- mean(m^2); c(skew = mean(m^3) / m2^1.5, kurt = mean(m^4) / m2^2 - 3) }
win <- function(x, from, to = "9999S9") x[names(x) >= from & names(x) <= to]
metrics <- function(level, rf, k = 2, mkt = NULL, gold = NULL, bond = NULL, from = "2015S1", to = "2026S1") {
  lv <- win(level, from, to); lv <- lv[!is.na(lv)]
  l <- log(lv); r <- diff(l); n <- length(r); p <- names(r)
  ex <- r - rf[p]
  ar <- summary(lm(r[-1] ~ r[-n]))$coefficients
  rho <- ar[2, 1]; rho_p <- ar[2, 4]
  unsm <- if (rho > 0 && rho_p < 0.10) { u <- (r[-1] - rho * r[-n]) / (1 - rho); 100 * sd(u) * sqrt(k) } else NA
  cum <- exp(l - l[1]); mm <- mom(r)
  yrs <- n / k
  out <- c(T = n,
           trend = 100 * k * coef(lm(l ~ seq_along(l)))[[2]],
           geo_annual = 100 * (exp((unname(l[length(l)]) - unname(l[1])) / yrs) - 1),
           cumulative = 100 * (exp(unname(l[length(l)]) - unname(l[1])) - 1),
           arith_annual = 100 * k * mean(r),
           vol = 100 * sd(r) * sqrt(k), vol_unsmoothed = unsm,
           sharpe = mean(ex) / sd(ex) * sqrt(k),
           sortino = mean(r) / sqrt(mean(pmin(r, 0)^2)) * sqrt(k),
           mdd = 100 * min(cum / cummax(cum) - 1),
           var95 = -100 * unname(quantile(r, 0.05)),
           skew = unname(mm["skew"]), exkurt = unname(mm["kurt"]),
           ar1 = rho, ar1_p = rho_p,
           ljungbox_p = Box.test(r, lag = 2, type = "Ljung-Box")$p.value)
  if (!is.null(mkt)) {
    m <- diff(log(win(mkt, from, to)))[p]; exm <- m - rf[p]
    f1 <- summary(lm(ex ~ exm))$coefficients
    out <- c(out, corr_mkt = cor(r, m), beta_mkt = f1[2, 1], beta_mkt_p = f1[2, 4],
             jensen_alpha = 100 * k * f1[1, 1], jensen_alpha_p = f1[1, 4])
    lag_m <- c(NA, exm[-length(exm)])
    f2 <- lm(ex ~ exm + lag_m); out <- c(out, beta_sum_lagged = sum(coef(f2)[2:3]))
  }
  if (!is.null(gold)) {
    gg <- diff(log(win(gold, from, to)))[p]; exg <- gg - rf[p]
    out <- c(out, corr_gold = cor(r, gg))
    if (!is.null(bond)) {                       # Huberman-Kandel spanning on equities, bonds and gold
      bb <- diff(log(win(bond, from, to)))[p]; exb <- bb - rf[p]; out <- c(out, corr_bond = cor(r, bb))
      u <- lm(ex ~ exm + exb + exg); rr <- lm(I(ex - exg) ~ 0 + I(exm - exg) + I(exb - exg)); K <- 3
    } else {                                    # equities and gold
      u <- lm(ex ~ exm + exg); rr <- lm(I(ex - exg) ~ 0 + I(exm - exg)); K <- 2
    }
    su <- summary(u)$coefficients
    ssr_u <- sum(resid(u)^2); ssr_r <- sum(resid(rr)^2)
    Fhk <- ((ssr_r - ssr_u) / 2) / (ssr_u / (n - K - 1))
    out <- c(out, hk_alpha = 100 * k * su[1, 1], hk_alpha_p = su[1, 4], hk_sum_betas = sum(su[-1, 1]),
             hk_F = Fhk, hk_p = pf(Fhk, 2, n - K - 1, lower.tail = FALSE))
  }
  out
}
## difference of Sharpe ratios, circular block bootstrap of paired returns (block length L)
sharpe_diff <- function(a, b, rf, k = 2, from = "2015S1", to = "2026S1", L = 2, B = 5000, seed = 2026) {
  ra <- diff(log(win(a, from, to))); rb <- diff(log(win(b, from, to)))[names(ra)]
  ea <- ra - rf[names(ra)]; eb <- rb - rf[names(ra)]
  sh <- function(e, r) mean(e) / sd(e) * sqrt(k)
  d0 <- sh(ea, ra) - sh(eb, rb); n <- length(ra)
  set.seed(seed)
  ds <- replicate(B, {
    st <- sample.int(n, ceiling(n / L), replace = TRUE)
    idx <- as.vector(sapply(st, function(s) ((s - 1 + 0:(L - 1)) %% n) + 1))[1:n]
    sh(ea[idx], ra[idx]) - sh(eb[idx], rb[idx]) })
  c(diff = d0, p = mean(abs(ds - d0) >= abs(d0)), se = sd(ds))
}
## =====================================================================================
## 4. Priority sensitivity tests: benchmark dating, K50 discontinuity, ex-ante selection
## =====================================================================================
S <- IS$S
cog <- list("Cognac 100, unweighted" = S[, "Cognac 100 (EW)"], "Cognac 100, value-weighted" = S[, "Cognac 100 (VW)"],
            "Heritage 100" = S[, "Heritage 100"])
tab <- function(BS, series = cog, from = "2015S1", to = "2026S1") {
  ser <- series; for (b in colnames(BS)) ser[[b]] <- BS[, b]
  suppressWarnings(t(sapply(ser, metrics, rf = RF_S, mkt = BS[, "MSCI World"], gold = BS[, "Gold"], bond = BS[, BOND], from = from, to = to)))
}
## ---- 4.1 benchmark dating: mean of the period (baseline) vs end of period
T_mean <- tab(BS_mean); T_end <- tab(BS_end)
SD_mean <- t(sapply(names(cog), function(s) sharpe_diff(cog[[s]], BS_mean[, "MSCI World"], RF_S)))
SD_end  <- t(sapply(names(cog), function(s) sharpe_diff(cog[[s]], BS_end[, "MSCI World"], RF_S)))
## ---- 4.2 K50 discontinuity (+17.2% in January 2026): estimate without the 2026S1 window; K500 as alternative
K50_cut <- rbind("K50, 2015S1-2025S2" = metrics(BS_mean[, "Classic cars (Hagerty K50)"], RF_S, from = "2015S1", to = "2025S2"),
                 "K50, 2015S1-2026S1" = metrics(BS_mean[, "Classic cars (Hagerty K50)"], RF_S),
                 "K500, 2015S1-2026S1" = metrics(BS_mean[, "Classic cars (Hagerty K500)"], RF_S))
## ---- 4.3a basket ranked on the first sub-period only (no look-ahead)
rank_until <- function(d, last_year) rank_keys(d[as.integer(format(d$date, "%Y")) <= last_year, ], "perQ")
sel <- list()
for (ly in c(2018, 2020)) {
  Bx <- rank_until(elig, ly)$Cle_produit[1:100]
  ix <- rebase(run(Bx, "perS"), c("2016S1", "2016S2"))
  hx <- rebase(run(rank_keys(Hk[as.integer(format(Hk$date, "%Y")) <= ly, ], "perS")$Cle_produit[1:100], "perS", data = Hk), c("2016S1", "2016S2"))
  sel[[paste0("Cognac 100 ranked on 2006-", ly)]] <- list(keys = Bx, overlap = length(intersect(Bx, B)), idx = ix)
  sel[[paste0("Heritage 100 ranked on 2006-", ly)]] <- list(keys = NULL, overlap = length(intersect(rank_keys(Hk[as.integer(format(Hk$date, "%Y")) <= ly, ], "perS")$Cle_produit[1:100], HB)), idx = hx)
}
cmp_idx <- function(x, base, from = "2015S1", to = "2026S1") {
  m <- metrics(x, RF_S, from = from, to = to); rb <- diff(log(win(base, from, to))); rx <- diff(log(win(x, from, to)))[names(rb)]
  c(trend = m[["trend"]], vol = m[["vol"]], sharpe = m[["sharpe"]], corr_baseline = cor(rx, rb), level_end = unname(win(x, to, to)))
}
SEL <- t(sapply(names(sel), function(n) c(overlap = sel[[n]]$overlap,
             cmp_idx(sel[[n]]$idx, if (grepl("^Cognac", n)) S[, "Cognac 100 (EW)"] else S[, "Heritage 100"]))))
SEL <- rbind("Cognac 100 (baseline, ranked on 2006-2026)" = c(overlap = 100, cmp_idx(S[, "Cognac 100 (EW)"], S[, "Cognac 100 (EW)"])),
             "Heritage 100 (baseline, ranked on 2006-2026)" = c(overlap = 100, cmp_idx(S[, "Heritage 100"], S[, "Heritage 100"])), SEL)
## ---- 4.3c the basket ranked on 2006-2018 sales, estimated on 2019S1-2026S1 sales only, as an index built in real time would be
Bx18 <- sel[["Cognac 100 ranked on 2006-2018"]]$keys
ix19 <- tpd(D[D$Cle_produit %in% Bx18 & D$perS >= "2019S1", ], "perS"); ix19 <- ix19 / ix19[["2019S1"]] * 100
b19 <- S[, "Cognac 100 (EW)"][names(ix19)]; b19 <- b19 / b19[["2019S1"]] * 100
EXANTE <- rbind("Basket ranked on 2006-2018 sales, estimated on 2019S1-2026S1 sales" = metrics(ix19, RF_S, from = "2019S1"),
                "Cognac 100 (baseline), 2019S1-2026S1" = metrics(b19, RF_S, from = "2019S1"))[, c("T", "trend", "geo_annual", "vol", "sharpe")]
EXANTE <- cbind(EXANTE, overlap = c(length(intersect(Bx18, B)), 100),
                corr_baseline = c(cor(diff(log(ix19)), diff(log(b19))), 1))
## ---- 4.3b price strata: alternative mixtures with the same number of components (unequal variances on 2015-2016
##      prices; baseline variance model on full-period prices), same weights logic
gm_V    <- Mclust(log(med_ante), G = G_S, modelNames = "V", verbose = FALSE)
gm_full <- Mclust(log(med_full), G = G_S, modelNames = gm_base$modelName, verbose = FALSE)
lab_V <- mix_lab(gm_V, med_ante); lab_full <- mix_lab(gm_full, med_full)
strata_build <- function(lab, med) {
  labs <- sort(unique(lab)); idx <- sapply(labs, function(s) rebase(run(B[lab == s], "perS"), c("2016S1", "2016S2"))[rownames(S)])
  colnames(idx) <- paste0("A", labs - 1)
  post <- rownames(S)[rownames(S) >= "2015S1"]; L <- log(idx[post, , drop = FALSE] / 100)
  for (j in seq_len(ncol(L))) for (i in seq_len(nrow(L))[-1]) if (is.na(L[i, j])) L[i, j] <- L[i - 1, j]
  b1516 <- D[D$Cle_produit %in% B & yr %in% 2015:2016, ]
  v <- tapply(b1516$Prix_bouteille_eur, lab[b1516$Cle_produit], sum)[as.character(labs)]
  W <- list(equal = rep(1 / length(labs), length(labs)), count = as.numeric(table(lab)[as.character(labs)]) / length(B), value = as.numeric(v / sum(v)))
  comp <- sapply(W, function(w) { x <- rep(NA_real_, nrow(S)); names(x) <- rownames(S); x[post] <- 100 * exp(L %*% w); rebase(x, c("2016S1", "2016S2")) })
  colnames(comp) <- paste("Composite,", names(W), "weights")
  list(idx = idx, comp = comp, W = W, n = table(lab), range = tapply(med, lab, range))
}
ST_base <- strata_build(lab_base, med_ante); ST_V <- strata_build(lab_V, med_ante); ST_full <- strata_build(lab_full, med_full)
ST_tab <- function(st) t(sapply(c(colnames(st$idx), colnames(st$comp)), function(cn) {
  x <- if (cn %in% colnames(st$idx)) st$idx[, cn] else st$comp[, cn]; m <- metrics(x, RF_S); c(trend = m[["trend"]], vol = m[["vol"]], mdd = m[["mdd"]]) }))
## =====================================================================================
## 5. Inference on the indices
##    5.1 period coefficients with HC1 standard errors (relative to the 2016 average)
##    5.2 bootstrap of transactions within each period (B = 1000): 95% percentile bands
##        and full-chain inference on Sharpe difference, beta and alpha
##    5.3 time-varying product effects: chained bilateral TPD and rolling-window (movement splice)
## =====================================================================================
tpd_se <- function(d, per, base = c("2016S1", "2016S2")) {
  pers <- per_order(d[[per]])
  np <- length(unique(d$Cle_produit))
  X <- cbind(as.matrix(dummies(factor(d$Cle_produit, levels = srt(d$Cle_produit)))),
             lvol = d$lvol - mean(d$lvol),
             as.matrix(dummies(factor(d[[per]], levels = pers), TRUE)),
             as.matrix(sale_X(d)))
  q <- qr(X); keep <- sort(q$pivot[seq_len(q$rank)]); X <- X[, keep]
  pidx <- match(np + 1 + seq_len(length(pers) - 1), keep)                     # positions of the period dummies
  if (anyNA(pidx)) stop("period effect not identified")
  fit <- lm.fit(X, d$lp); e <- fit$residuals; n <- nrow(X); k <- ncol(X)
  XtXi <- chol2inv(chol(crossprod(X))); meat <- crossprod(X * e)
  V <- XtXi %*% meat %*% XtXi * n / (n - k)
  b <- c(0, fit$coefficients[pidx]); Vp <- rbind(0, cbind(0, V[pidx, pidx]))
  names(b) <- pers; dimnames(Vp) <- list(pers, pers)
  bi <- which(pers %in% base); cvec <- rep(0, length(pers)); cvec[bi] <- 1 / length(bi)
  theta <- b - sum(cvec * b)
  se <- sapply(seq_along(pers), function(t) { a <- -cvec; a[t] <- a[t] + 1; sqrt(drop(t(a) %*% Vp %*% a)) })
  data.frame(period = pers, theta = theta, se = se, index = 100 * exp(theta),
             lo95 = 100 * exp(theta - 1.96 * se), hi95 = 100 * exp(theta + 1.96 * se),
             n = as.integer(table(factor(d[[per]], levels = pers))), row.names = NULL)
}
dC <- D[D$Cle_produit %in% B, ]; dH <- Hk[Hk$Cle_produit %in% HB, ]
SE_C <- tpd_se(dC, "perS"); SE_H <- tpd_se(dH, "perS")
## ---- 5.2 bootstrap within periods
boot_idx <- function(d, B_, seed) {
  set.seed(seed)                                    # generator state fixed just before the bootstrap
  sp <- split(seq_len(nrow(d)), d$perS)
  lapply(seq_len(B_), function(b) unlist(lapply(sp, function(i) i[sample.int(length(i), length(i), replace = TRUE)]), use.names = FALSE))
}
NB <- 1000
bootC <- sapply(boot_idx(dC, NB, 20261114), function(i) rebase(tpd(dC[i, ], "perS"), c("2016S1", "2016S2"))[rownames(IS$S)])
bootH <- sapply(boot_idx(dH, NB, 20261115), function(i) rebase(tpd(dH[i, ], "perS"), c("2016S1", "2016S2"))[rownames(IS$S)])
band <- function(M, point) data.frame(period = rownames(IS$S), index = point[rownames(IS$S)],
                                      lo95 = apply(M, 1, quantile, 0.025, na.rm = TRUE), hi95 = apply(M, 1, quantile, 0.975, na.rm = TRUE), row.names = NULL)
BAND_C <- band(bootC, IS$S[, "Cognac 100 (EW)"]); BAND_H <- band(bootH, IS$S[, "Heritage 100"])
chain_stats <- function(M, BS) {
  t(apply(M, 2, function(x) {
    names(x) <- rownames(IS$S)
    m <- suppressWarnings(metrics(x, RF_S, mkt = BS[, "MSCI World"], gold = BS[, "Gold"], bond = BS[, BOND]))
    s1 <- function(z) { r <- diff(log(win(z, "2015S1", "2026S1"))); e <- r - RF_S[names(r)]; mean(e) / sd(e) * sqrt(2) }
    c(trend = m[["trend"]], geo = m[["geo_annual"]], vol = m[["vol"]], sharpe = m[["sharpe"]],
      sharpe_diff = s1(x) - s1(BS[, "MSCI World"]), beta = m[["beta_mkt"]], alpha = m[["jensen_alpha"]],
      hk_alpha = m[["hk_alpha"]], hk_p = m[["hk_p"]], level_2026S1 = unname(x["2026S1"]), level_2015S1 = unname(x["2015S1"]))
  }))
}
CH_C_mean <- chain_stats(bootC, BS_mean); CH_H_mean <- chain_stats(bootH, BS_mean)
CH_C_end  <- chain_stats(bootC, BS_end);  CH_H_end  <- chain_stats(bootH, BS_end)
ci <- function(M) t(apply(M, 2, function(z) c(q025 = unname(quantile(z, .025, na.rm = TRUE)), median = median(z, na.rm = TRUE),
                                             q975 = unname(quantile(z, .975, na.rm = TRUE)), share_negative = mean(z < 0, na.rm = TRUE))))
## ---- 5.3 time-varying product effects
chained <- function(d) {
  pers <- per_order(d$perS); g <- c(0)
  for (t in 2:length(pers)) {
    s <- d[d$perS %in% pers[(t - 1):t], ]; s <- s[s$Cle_produit %in% intersect(s$Cle_produit[s$perS == pers[t - 1]], s$Cle_produit[s$perS == pers[t]]), ]
    g[t] <- if (nrow(s) > 0 && length(unique(s$perS)) == 2) g[t - 1] + log(tpd(s, "perS", house = length(unique(s$auction_house)) > 1)[2] / 100) else g[t - 1]
  }
  rebase(setNames(100 * exp(g), pers), c("2016S1", "2016S2"))
}
rolling <- function(d, w = 6) {                    # window of w semesters, movement splice on the last period
  pers <- per_order(d$perS); g <- log(tpd(d[d$perS %in% pers[1:w], ], "perS") / 100)[pers[1:w]]
  for (t in (w + 1):length(pers)) {
    s <- d[d$perS %in% pers[(t - w + 1):t], ]; ix <- tpd(s, "perS")
    g[pers[t]] <- g[pers[t - 1]] + log(ix[pers[t]] / ix[pers[t - 1]])
  }
  rebase(setNames(100 * exp(g), pers), c("2016S1", "2016S2"))
}
TV <- list("Cognac 100, chained" = chained(dC), "Cognac 100, rolling 6 semesters" = rolling(dC),
           "Heritage 100, chained" = chained(dH), "Heritage 100, rolling 6 semesters" = rolling(dH))
## ---- 5.4 two-level bootstrap of the Sharpe difference: transactions within periods (first stage)
##      x circular blocks of periods (second stage, L = 2), same blocks for cognac and the MSCI World
sharpe_diff_2level <- function(M, mkt, L = 2, seed = 2027) {
  set.seed(seed)
  per <- rownames(IS$S); post <- per[per >= "2015S1" & per <= "2026S1"]
  rm_ <- diff(log(mkt[post])); n <- length(rm_); rfp <- RF_S[names(rm_)]
  out <- apply(M, 2, function(x) {
    rc <- diff(log(x[post])); st <- sample.int(n, ceiling(n / L), replace = TRUE)
    idx <- as.vector(sapply(st, function(s) ((s - 1 + 0:(L - 1)) %% n) + 1))[1:n]
    ec <- rc[idx] - rfp[idx]; em <- rm_[idx] - rfp[idx]
    mean(ec) / sd(ec) * sqrt(2) - mean(em) / sd(em) * sqrt(2) })
  out
}
SD2 <- list(C_mean = sharpe_diff_2level(bootC, BS_mean[, "MSCI World"]), C_end = sharpe_diff_2level(bootC, BS_end[, "MSCI World"]),
            H_mean = sharpe_diff_2level(bootH, BS_mean[, "MSCI World"]), H_end = sharpe_diff_2level(bootH, BS_end[, "MSCI World"]))
SD2_tab <- t(sapply(SD2, function(z) c(q025 = unname(quantile(z, .025)), median = median(z), q975 = unname(quantile(z, .975)), share_ge0 = mean(z >= 0))))
## ---- 5.5 significance of the gaps between the price strata and between the two weightings of the Cognac 100, 2015S1-2026S1:
##      (i) bootstrap of transactions within semesters, the four indices re-estimated on the same draw (1,000 draws);
##      (ii) circular block bootstrap of the paired semi-annual returns (blocks of two semesters, 5,000 draws);
##      (iii) two-level bootstrap, one block draw per transaction draw. Statistics: gap in trend return and in mean log return.
post_g <- rownames(S)[rownames(S) >= "2015S1" & rownames(S) <= "2026S1"]
sA <- unname(strate[dC$Cle_produit])
GB <- lapply(boot_idx(dC, NB, 20261216), function(i) {
  d <- dC[i, ]; s_ <- sA[i]; w <- ave(d$Prix_bouteille_eur, d$Cle_produit, FUN = mean)
  out <- cbind(EW = rebase(tpd(d, "perS"), c("2016S1", "2016S2"))[post_g], VW = rebase(tpd(d, "perS", w), c("2016S1", "2016S2"))[post_g])
  for (lab in SLAB) out <- cbind(out, rebase(tpd(d[s_ == lab, ], "perS"), c("2016S1", "2016S2"))[post_g])
  colnames(out) <- c("EW", "VW", SLAB); out })
trend_l <- function(l) 200 * unname(coef(lm(l ~ seq_along(l)))[2])
circ <- function(n, L) { st <- sample.int(n, ceiling(n / L), replace = TRUE); as.vector(sapply(st, function(s) ((s - 1 + 0:(L - 1)) %% n) + 1))[1:n] }
nw_t <- function(d, lag = 1) { n <- length(d); e <- d - mean(d); g0 <- sum(e^2) / n; g1 <- sum(e[-1] * e[-n]) / n
  mean(d) / sqrt((g0 + 2 * (1 - 1 / (lag + 1)) * g1) / n) }
gap_stats <- function(xa, xb) c(trend = trend_l(log(xa) - log(xb)), mean = 200 * mean(diff(log(xa)) - diff(log(xb))))
PT <- cbind(EW = S[post_g, "Cognac 100 (EW)"], VW = S[post_g, "Cognac 100 (VW)"], S[post_g, SLAB, drop = FALSE]); colnames(PT) <- c("EW", "VW", SLAB)
GAP <- do.call(rbind, lapply(list(c("Price strata: A0 minus A1", SLAB[1], SLAB[G_S]), c("Cognac 100: unweighted minus value-weighted", "EW", "VW")), function(z) {
  a <- z[2]; b <- z[3]; est <- gap_stats(PT[, a], PT[, b]); d <- diff(log(PT[, a])) - diff(log(PT[, b])); n <- length(d)
  G <- t(sapply(GB, function(M) gap_stats(M[, a], M[, b])))
  set.seed(2026); Tb <- t(replicate(5000, { i <- circ(n, 2); c(trend = trend_l(c(0, cumsum(d[i]))), mean = 200 * mean(d[i])) }))
  set.seed(2027); T2 <- t(sapply(GB, function(M) { dd <- diff(log(M[, a])) - diff(log(M[, b])); i <- circ(n, 2)
    c(trend = trend_l(c(0, cumsum(dd[i]))), mean = 200 * mean(dd[i])) }))
  do.call(rbind, lapply(c("trend", "mean"), function(st) data.frame(comparison = z[1], statistic = st, estimate = est[[st]],
    tx_q025 = unname(quantile(G[, st], .025)), tx_q975 = unname(quantile(G[, st], .975)), tx_p = 2 * min(mean(G[, st] <= 0), mean(G[, st] >= 0)),
    blocks_q025 = unname(quantile(Tb[, st], .025)), blocks_q975 = unname(quantile(Tb[, st], .975)), blocks_p = mean(abs(Tb[, st] - est[[st]]) >= abs(est[[st]])),
    twolevel_q025 = unname(quantile(T2[, st], .025)), twolevel_q975 = unname(quantile(T2[, st], .975)),
    twolevel_p = 2 * min(mean(T2[, st] <= 0), mean(T2[, st] >= 0)),
    newey_west_t = if (st == "mean") nw_t(d) else NA_real_, corr_returns = cor(diff(log(PT[, a])), diff(log(PT[, b]))), n_returns = n)))
}))
cat("Gap tests: strata trend gap", round(GAP$estimate[1], 2), "two-level p", round(GAP$twolevel_p[1], 2),
    "| weighting trend gap", round(GAP$estimate[3], 2), "two-level p", round(GAP$twolevel_p[3], 2), "\n")
## =====================================================================================
## 6. Returns, costs, comparison indices and data robustness
## =====================================================================================
S <- IS$S; b16 <- c("2016S1", "2016S2")
## ---- 6.1 long run on a common window starting in 2007S2, the first semester in which each basket records at least 10 sales
##      (rare whisky starts in 2007; Bitcoin, from 2014, is left out). No back-cast: the Cognac 100 keeps its own basket.
LR_FROM <- "2007S2"
LR_series <- list("Cognac 100" = S[, "Cognac 100 (EW)"], "Heritage 100" = S[, "Heritage 100"])
for (b in setdiff(colnames(BS_mean), "Bitcoin")) LR_series[[b]] <- BS_mean[, b]
T_long_common <- suppressWarnings(t(sapply(LR_series, metrics, rf = RF_S, mkt = BS_mean[, "MSCI World"], gold = BS_mean[, "Gold"], bond = BS_mean[, BOND], from = LR_FROM, to = "2026S1")))
## long-run returns for every start between 2007S1 and 2010S1 (Online Appendix F)
nC_S <- table(D$perS[D$Cle_produit %in% B]); nH_S <- table(Hk$perS[Hk$Cle_produit %in% HB])
LR_START <- do.call(rbind, lapply(paste0(rep(2007:2010, each = 2), c("S1", "S2"))[1:7], function(st) {
  m <- function(x) metrics(x, RF_S, from = st, to = "2026S1")
  c100 <- m(S[, "Cognac 100 (EW)"]); h100 <- m(S[, "Heritage 100"])
  data.frame(start = st, sales_C100 = as.integer(nC_S[st]), sales_H100 = as.integer(nH_S[st]),
             C100_trend = c100[["trend"]], C100_geo = c100[["geo_annual"]], H100_trend = h100[["trend"]], H100_geo = h100[["geo_annual"]],
             MSCI_trend = m(BS_mean[, "MSCI World"])[["trend"]], Gold_trend = m(BS_mean[, "Gold"])[["trend"]],
             Wine_trend = m(BS_mean[, "Fine wine (Liv-ex 1000)"])[["trend"]]) }))
stopifnot(all(nC_S[LR_FROM] >= 10, nH_S[LR_FROM] >= 10))
## ---- 6.2 real returns (euro-area HICP, FRED CP0000EZ19M086NEST, semester mean)
real <- function(x) x / HICP_S[names(x)] * 100
REAL <- t(sapply(c(list("Cognac 100, unweighted" = S[, "Cognac 100 (EW)"], "Heritage 100" = S[, "Heritage 100"]),
                  lapply(c(MSCI = "MSCI World", Bonds = BOND, P6040 = "60/40 portfolio", Gold = "Gold", Wine = "Fine wine (Liv-ex 1000)", Whisky = "Rare whisky (RW Icon 100)"), function(b) BS_mean[, b])),
                function(x) { x <- real(x); a <- metrics(x, RF_S, from = "2015S1"); z <- metrics(x, RF_S, from = LR_FROM)
                  c(trend_2015 = a[["trend"]], geo_2015 = a[["geo_annual"]], trend_2007 = z[["trend"]], geo_2007 = z[["geo_annual"]]) }))
## ---- 6.3 net of transaction costs: buyer's premium bp on purchase, seller's commission sc on sale, holding H years
net <- function(g, H, bp, sc) 100 * (((1 + g / 100)^H * (1 - sc) / (1 + bp))^(1 / H) - 1)
grid <- expand.grid(H = c(5, 10, 20), costs = c("bp 10% / sc 10%", "bp 20% / sc 10%", "bp 25% / sc 15%"), stringsAsFactors = FALSE)
cst <- list("bp 10% / sc 10%" = c(.10, .10), "bp 20% / sc 10%" = c(.20, .10), "bp 25% / sc 15%" = c(.25, .15))
g_tr <- T_mean["Cognac 100, unweighted", "trend"]; g_geo <- T_mean["Cognac 100, unweighted", "geo_annual"]
g_long <- T_long_common["Cognac 100", "trend"]
NET <- cbind(grid, t(mapply(function(H, cc) c(net_trend_2015 = net(g_tr, H, cst[[cc]][1], cst[[cc]][2]),
                                            net_geo_2015 = net(g_geo, H, cst[[cc]][1], cst[[cc]][2]),
                                            net_trend_longrun = net(g_long, H, cst[[cc]][1], cst[[cc]][2]),
                                            required_gross = 100 * (((1 + cst[[cc]][1]) / (1 - cst[[cc]][2]))^(1 / H) - 1)), grid$H, grid$costs)))
## ---- 6.4 comparison indices: mean and median price per litre of the basket lots (no quality control)
pl <- D$Prix_bouteille_eur / D$Volume_cl_corr * 100
simple <- function(keep, f) { x <- tapply(pl[keep], D$perS[keep], f); x <- x[per_order(names(x))]; rebase(x, b16) }
inC <- D$Cle_produit %in% B; inH <- D$Cle_produit %in% HB & D$agent_id != "Unknown" & (D$Famille == "Heritage" | D$Epoque_classe == OLD_ERA)
liq <- D$Famille %in% c("Core", "Prestige") & D$Epoque_classe != OLD_ERA
COMP <- list("Cognac 100, mean price" = simple(inC, mean), "Cognac 100, median price" = simple(inC, median),
             "Heritage 100, mean price" = simple(inH, mean), "Heritage 100, median price" = simple(inH, median),
             "Liquid market, median price" = simple(liq, median))
cmp <- function(x, base) { x <- x[rownames(S)]; names(x) <- rownames(S); m <- metrics(x, RF_S)
  rb <- diff(log(win(base, "2015S1", "2026S1"))); rx <- diff(log(win(x, "2015S1", "2026S1")))[names(rb)]
  c(trend = m[["trend"]], geo = m[["geo_annual"]], vol = m[["vol"]], corr_baseline = cor(rx, rb), level_2026S1 = unname(x["2026S1"])) }
COMP_tab <- t(sapply(names(COMP), function(n) cmp(COMP[[n]], if (grepl("^Heritage", n)) S[, "Heritage 100"] else S[, "Cognac 100 (EW)"])))
## ---- 6.5 data robustness of the Cognac 100 and Heritage 100
alt_run <- function(d, keys, lp = NULL, keyvar = NULL) { d <- d[d$Cle_produit %in% keys, ]; if (!is.null(lp)) d$lp <- lp[d$.row]
  if (!is.null(keyvar)) d$Cle_produit <- d[[keyvar]]; rebase(tpd(d, "perS"), b16) }
D$.row <- seq_len(nrow(D)); Hk$.row <- match(Hk$ID, D$ID)
lp_prem <- log((D$`Price realized (euro)` / D$N_bouteilles) / D$Volume_cl_corr * 100)       # buyer's premium included where published
venue <- function(d) paste(d$Cle_produit, d$auction_house, d$country, d$format, sep = " @ ")   # product x sale venue
D$cell <- venue(D); Hk$cell <- venue(Hk)
ROB <- list("Cognac 100, premium-inclusive prices" = list(alt_run(D, B, lp_prem), "C"),
            "Cognac 100, observed volumes only" = list(alt_run(D[D$Volume_inferred == 0, ], B), "C"),
            "Cognac 100, product x sale-venue cells" = list(alt_run(D, B, keyvar = "cell"), "C"),
            "Heritage 100, premium-inclusive prices" = list(alt_run(Hk, HB, lp_prem), "H"),
            "Heritage 100, observed volumes only" = list(alt_run(Hk[Hk$Volume_inferred == 0, ], HB), "H"),
            "Heritage 100, product x sale-venue cells" = list(alt_run(Hk, HB, keyvar = "cell"), "H"))
ROB_tab <- t(sapply(names(ROB), function(n) cmp(ROB[[n]][[1]], if (ROB[[n]][[2]] == "H") S[, "Heritage 100"] else S[, "Cognac 100 (EW)"])))
## ---- 6.6 price strata: baseline mixture vs unequal variances and full-period prices
KS <- list("Baseline" = ST_base, "Unequal variances" = ST_V, "Full-period prices" = ST_full)
KS <- lapply(KS, function(st) list(n = st$n, tab = ST_tab(st), range = st$range))
stopifnot(all.equal(unname(ST_base$idx[, 1]), unname(S[, SLAB[1]])))
BIC_all <- mclustBIC(log(med_ante), G = 1:6, modelNames = c("E", "V"), verbose = FALSE)
ICL_all <- mclustICL(log(med_ante), G = 1:6, modelNames = c("E", "V"), verbose = FALSE)
## ---- 6.7 co-movement classes (Online Appendix F): clusterwise version of equation (1) on the Cognac 100, 2015S1-2026S1.
##      Each product belongs to one of two classes with its own semi-annual path; product, volume and sale-condition effects
##      are common. Alternating least squares (classification EM) from 12 random partitions; agreement by adjusted Rand index.
lc_fit <- function(d, K = 2, seeds = 20261126 + 1:12) {
  pers <- per_order(d$perS); tt <- match(d$perS, pers); prods <- srt(d$Cle_produit); pk <- match(d$Cle_produit, prods)
  P <- dummies(factor(d$Cle_produit, levels = prods)); SV <- cbind(Matrix(d$lvol - mean(d$lvol), ncol = 1, sparse = TRUE), sale_X(d))
  fit_part <- function(cl) {
    cls <- cl[pk]; Tm <- dummies(factor(d$perS, levels = pers), TRUE)
    X <- as.matrix(cbind(P, SV, do.call(cbind, lapply(1:K, function(c) Tm * (cls == c)))))
    q <- qr(X); keep <- sort(q$pivot[seq_len(q$rank)]); b <- rep(0, ncol(X)); b[keep] <- qr.coef(qr(X[, keep]), d$lp)
    delta <- sapply(1:K, function(c) c(0, b[ncol(P) + ncol(SV) + (c - 1) * (length(pers) - 1) + seq_len(length(pers) - 1)]))
    list(common = as.numeric(SV %*% b[ncol(P) + seq_len(ncol(SV))]), delta = delta, ssr = sum((d$lp - X %*% b)^2))
  }
  reassign <- function(f) { r <- d$lp - f$common
    sapply(seq_along(prods), function(k) { i <- which(pk == k)
      which.min(sapply(1:K, function(c) { e <- r[i] - f$delta[tt[i], c]; sum((e - mean(e))^2) })) }) }
  lapply(seeds, function(seed) {
    set.seed(seed); cl <- sample(rep_len(1:K, length(prods)))
    for (it in 1:100) { new <- reassign(fit_part(cl)); if (length(unique(new)) < K || all(new == cl)) break; cl <- new }
    f <- fit_part(cl); list(cl = setNames(cl, prods), ssr = f$ssr, delta = f$delta)
  })
}
lc_trend <- function(dl) 200 * unname(coef(lm(dl ~ seq_along(dl)))[2])
dLC <- D[D$Cle_produit %in% B & as.integer(substr(D$perS, 1, 4)) >= 2015, ]
LC <- list(sale = lc_fit(dLC), house = lc_fit(transform(dLC, cty_w = "none", live_w = 0L)))
lc_tab <- function(R) { best <- which.min(sapply(R, `[[`, "ssr")); ref <- R[[best]]$cl
  T <- t(sapply(R, function(z) { o <- order(apply(z$delta, 2, lc_trend), decreasing = TRUE)        # class 1 = rising class
    cl <- match(z$cl, o); cur <- grepl("\\| current", names(z$cl))
    c(ssr = z$ssr, ari_best = adjustedRandIndex(z$cl, ref), n_rising = sum(cl == 1), n_falling = sum(cl == 2),
      trend_rising = lc_trend(z$delta[, o[1]]), trend_falling = lc_trend(z$delta[, o[2]]),
      current_rising = mean(cur[cl == 1]), current_falling = mean(cur[cl == 2]),
      upper_stratum_rising = mean(lab_base[names(z$cl)][cl == 1] == G_S), upper_stratum_falling = mean(lab_base[names(z$cl)][cl == 2] == G_S)) }))
  data.frame(start = seq_along(R), T)[order(T[, "ssr"]), ] }
LC_tab <- rbind(data.frame(spec = "sale conditions", lc_tab(LC$sale)), data.frame(spec = "auction house only", lc_tab(LC$house)))
LC_ari_specs <- adjustedRandIndex(LC$sale[[which.min(sapply(LC$sale, `[[`, "ssr"))]]$cl, LC$house[[which.min(sapply(LC$house, `[[`, "ssr"))]]$cl)
cat("Co-movement classes: agreement of the best partitions across specifications (ARI):", round(LC_ari_specs, 2), "\n")
## ---- 6.8 bottling-period premium and the 1960 threshold (Online Appendix Table E2), non-vintage lots
X2 <- D[D$Vintage == 0, ]
X2$ref <- sub("^((?:[^|]*\\|){3}[^|]*)\\|[^|]*\\|", "\\1|", X2$Cle_produit, perl = TRUE)        # product key without the bottling field
X2$dec <- suppressWarnings(as.integer(substr(X2$Epoque_bouteille, 1, 4)))
X2$per <- ifelse(!is.na(X2$dec), ifelse(X2$dec < 1940, "Before 1940", paste0(X2$dec, "s")),
          ifelse(X2$Epoque_classe == "old (undated label)", "Old label, undated", "current"))
np2 <- tapply(X2$per, X2$ref, function(z) length(unique(z))); A2s <- X2[X2$ref %in% names(np2)[np2 >= 2], ]
A2s$per <- relevel(factor(A2s$per), "current")
mE <- lm(lp ~ per + factor(ref) + factor(perS) + factor(auction_house) + factor(cty_w) + live_w, A2s)
cE <- coef(mE)[grep("^per", names(coef(mE)))]
E2A <- data.frame(period = sub("^per", "", names(cE)), log_premium = cE, ratio = exp(cE),
                  lots = as.integer(table(A2s$per)[sub("^per", "", names(cE))]), row.names = NULL)
attr(E2A, "sample") <- c(lots = nrow(A2s), references = length(unique(A2s$ref)))
Bd <- X2[!is.na(X2$dec), ]; nd2 <- tapply(Bd$dec, Bd$ref, function(z) length(unique(z))); Bd <- Bd[Bd$ref %in% names(nd2)[nd2 >= 2], ]
Bd$age <- (2030 - Bd$dec) / 10
fE0 <- lp ~ age + factor(ref) + factor(perS) + factor(auction_house) + factor(cty_w) + live_w
m0 <- lm(fE0, Bd)
E2B <- as.data.frame(t(sapply(seq(1930, 1990, 10), function(T) { Bd$step <- as.integer(Bd$dec < T); m <- lm(update(fE0, . ~ . + step), Bd)
  c(T = T, lots_before = sum(Bd$step), step = coef(m)[["step"]], slope = coef(m)[["age"]],
    F_step = (sum(residuals(m0)^2) - sum(residuals(m)^2)) / (sum(residuals(m)^2) / m$df.residual), SSR = sum(residuals(m)^2)) })))
E2B$LR <- nrow(Bd) * (E2B$SSR - min(E2B$SSR)) / min(E2B$SSR)
cat("Table E2: panel A", attr(E2A, "sample"), "| panel B", nrow(Bd), "lots; threshold", E2B$T[which.min(E2B$SSR)], "\n")
## ---- 6.9 from the measured to the earned return (Figure 5): long-run trend, start in 2015, value weights, auction fees
##      (20% buyer's premium, 10% seller's commission, ten-year holding, Section 5.2 formula), inflation (HICP)
vw_tr <- T_mean["Cognac 100, value-weighted", "trend"]; vw_real <- metrics(real(S[, "Cognac 100 (VW)"]), RF_S)[["trend"]]
CASCADE <- data.frame(step = c("Cognac 100, trend 2007S2-2026S1", "Start in 2015", "Value weights", "Auction fees (20% / 10%, ten years)",
                               "Inflation (euro-area HICP)"),
                      return = c(T_long_common["Cognac 100", "trend"], T_mean["Cognac 100, unweighted", "trend"], vw_tr,
                                 net(vw_tr, 10, .20, .10), net(vw_real, 10, .20, .10)))
CASCADE$change <- c(NA, diff(CASCADE$return))
CASCADE_aside <- data.frame(series = c("Mean price per litre of the basket lots", "Median price per litre of the basket lots",
                                       "Cognac 100, unweighted, net of fees", "Cognac 100, unweighted, real", "Cognac 100, unweighted, real net of fees"),
  trend_2015 = c(COMP_tab["Cognac 100, mean price", "trend"], COMP_tab["Cognac 100, median price", "trend"],
                 net(T_mean["Cognac 100, unweighted", "trend"], 10, .20, .10), metrics(real(S[, "Cognac 100 (EW)"]), RF_S)[["trend"]],
                 net(metrics(real(S[, "Cognac 100 (EW)"]), RF_S)[["trend"]], 10, .20, .10)))
## ---- 6.10 implied emotional yield (Dimson, Pukthuanthong and Vorsatz 2026, simplified): shortfall of the mean excess return of
##      a cognac index relative to a portfolio of equities (MSCI World Net) and bonds (FTSE EuroBIG) with the same exposures,
##      Dimson betas (lags 0 and 1); gross of fees, and net of annualised auction fees (20% / 10%, ten-year holding)
TAU <- 100 * (1 - ((1 - 0.10) / (1 + 0.20))^(1 / 10))
ey <- function(level, from, to = "2026S1") {
  p <- names(win(level, from, to)); p <- p[!is.na(level[p])]
  r <- diff(log(level[p])); n <- length(r); rf <- RF_S[names(r)]
  fe <- diff(log(BS_mean[p, "MSCI World"])) - rf; fb <- diff(log(BS_mean[p, BOND])) - rf; ex <- r - rf
  l1 <- function(z) c(NA, z[-length(z)]); fe1 <- l1(fe); fb1 <- l1(fb)
  m <- lm(ex ~ fe + fe1 + fb + fb1); cf <- coef(m); sm <- summary(m)$coefficients
  b_eq <- sum(cf[c("fe", "fe1")]); b_bd <- sum(cf[c("fb", "fb1")])
  fmp <- 200 * (b_eq * mean(fe) + b_bd * mean(fb)); own <- 200 * mean(ex)
  c(T = n, beta_equities = b_eq, beta_bonds = b_bd, mean_excess_return = own, fmp_excess_return = fmp,
    ey_gross = fmp - own, t_alpha = -sm[1, 3], ey_net_of_fees = fmp - own + TAU)
}
EY <- rbind("Cognac 100, unweighted" = ey(S[, "Cognac 100 (EW)"], "2015S1"),
            "Cognac 100, value-weighted" = ey(S[, "Cognac 100 (VW)"], "2015S1"),
            setNames(lapply(SLAB, function(s_) ey(S[, s_], "2015S1")), paste("Stratum", substr(SLAB, 1, 2))) |> do.call(what = rbind),
            "Mean price per litre (no quality control)" = ey(COMP[["Cognac 100, mean price"]], "2015S1"),
            "Median price per litre (no quality control)" = ey(COMP[["Cognac 100, median price"]], "2015S1"),
            "Heritage 100" = ey(S[, "Heritage 100"], "2015S1"),
            "Cognac 100, 2007S2-2026S1" = ey(S[, "Cognac 100 (EW)"], LR_FROM),
            "Heritage 100, 2007S2-2026S1" = ey(S[, "Heritage 100"], LR_FROM),
            "Mean price per litre, 2007S2-2026S1" = ey(COMP[["Cognac 100, mean price"]], LR_FROM))
rownames(EY)[3:(2 + G_S)] <- paste("Stratum", substr(SLAB, 1, 2))

## =====================================================================================
## 8. Manuscript exhibits: Tables 4-7, index values with confidence bands (Appendix C),
##    price definitions by platform (Online Appendix E)
## =====================================================================================
S <- IS$S; b16 <- c("2016S1", "2016S2")
BEN <- c("Fine wine (Liv-ex 1000)", "Rare whisky (RW Icon 100)", "Classic cars (Hagerty K50)", "Classic cars (Hagerty K500)",
         "Rare coins (CRCI)", "Art (Artprice Global)", "Gold", "MSCI World", "S&P 500", BOND, "60/40 portfolio",
         "US housing (Case-Shiller)", "Bitcoin")
COG <- c(list("Cognac 100, unweighted" = S[, "Cognac 100 (EW)"], "Cognac 100, value-weighted" = S[, "Cognac 100 (VW)"],
              "Heritage 100" = S[, "Heritage 100"]),
         setNames(lapply(SLAB, function(s) S[, s]), paste("Stratum", substr(SLAB, 1, 2))),
         list("Composite, equal weights" = S[, "A composite egal"], "Composite, count weights" = S[, "A composite nb_cles"],
              "Composite, value weights" = S[, "A composite valeur"]))
## ---- 8.1 Table 4: 2015S1-2026S1, benchmarks as semester means; end-of-semester sensitivity
mk <- function(L, BS, from = "2015S1") suppressWarnings(t(sapply(L, metrics, rf = RF_S, mkt = BS[, "MSCI World"], gold = BS[, "Gold"], bond = BS[, BOND], from = from)))
TAB4     <- mk(c(COG, lapply(setNames(nm = BEN), function(b) BS_mean[, b])), BS_mean)
TAB4_end <- mk(c(COG[1:3], lapply(setNames(nm = BEN), function(b) BS_end[, b])), BS_end)
## ---- 8.2 Table 5: long run on the common window 2007S2-2026S1 (rare whisky starts in 2007; Bitcoin left out)
LR <- c(list("Cognac 100" = S[, "Cognac 100 (EW)"], "Heritage 100" = S[, "Heritage 100"],
             "Heritage, hedonic (OLS)" = HS[, "Heritage OLS"]), lapply(setNames(nm = setdiff(BEN, "Bitcoin")), function(b) BS_mean[, b]))
TAB5 <- mk(LR, BS_mean, from = LR_FROM)
SD5 <- t(sapply(names(LR)[1:3], function(s) sharpe_diff(LR[[s]], BS_mean[, "MSCI World"], RF_S, from = LR_FROM)))
## ---- 8.3 Table 6: correlations, betas (contemporaneous and Dimson), Jensen alpha, spanning
c6 <- c("corr_mkt", "beta_mkt", "beta_mkt_p", "beta_sum_lagged", "jensen_alpha", "jensen_alpha_p", "corr_gold",
        "hk_alpha", "hk_alpha_p", "hk_sum_betas", "hk_p")
TAB6 <- rbind(TAB4[names(COG), c6], TAB5[1:2, c6])
rownames(TAB6)[(nrow(TAB6) - 1):nrow(TAB6)] <- paste0(rownames(TAB5)[1:2], ", 2007-2026")
## ---- 8.3b decomposition of the spanning test (Kan and Zhou 2012 step-down) and portfolios of equities (MSCI World Net), euro
##      bonds (FTSE EuroBIG) and gold with and without the cognac index (semi-annual returns, 2015S1-2026S1): minimum-variance
##      and tangency portfolios, unconstrained and long-only (no short sales)
SPAN_ASSETS <- c("MSCI World", BOND, "Gold")
lo_minvar <- function(V, mu = NULL, target = NULL) {
  n <- ncol(V); Amat <- cbind(rep(1, n), diag(n)); bvec <- c(1, rep(0, n)); meq <- 1
  if (!is.null(target)) { Amat <- cbind(rep(1, n), mu, diag(n)); bvec <- c(1, target, rep(0, n)); meq <- 2 }
  w <- solve.QP(Dmat = 2 * V + diag(1e-10, n), dvec = rep(0, n), Amat = Amat, bvec = bvec, meq = meq)$solution
  w[w < 1e-9] <- 0; w / sum(w)
}
lo_tangency <- function(V, mu) {                 # long-only maximum Sharpe ratio: min w'Vw s.t. mu'w = 1, w >= 0, rescaled
  n <- ncol(V); if (all(mu <= 0)) return(rep(NA_real_, n))
  w <- solve.QP(Dmat = 2 * V + diag(1e-10, n), dvec = rep(0, n), Amat = cbind(mu, diag(n)), bvec = c(1, rep(0, n)), meq = 1)$solution
  w[w < 1e-9] <- 0; w / sum(w)
}
pf_vol <- function(w, V) 100 * sqrt(2 * drop(t(w) %*% V %*% w))
pf_sharpe <- function(w, V, mu) sqrt(2) * sum(w * mu) / sqrt(drop(t(w) %*% V %*% w))
span_in <- function(level, from = "2015S1", to = "2026S1") {
  p <- names(win(level, from, to)); r <- diff(log(level[p]))
  Fr <- sapply(SPAN_ASSETS, function(b_) diff(log(BS_mean[p, b_]))); rf <- as.numeric(RF_S[names(r)])
  list(R = cbind(Fr, cognac = r), EX = cbind(Fr - rf, cognac = r - rf))
}
port_stats <- function(R, EX) {
  K <- ncol(R) - 1; V <- cov(R); mu <- colMeans(EX)
  gmv <- function(V) { w <- solve(V, rep(1, ncol(V))); w / sum(w) }
  g0 <- gmv(V[1:K, 1:K]); g1 <- gmv(V); tw <- solve(V, mu); tw <- tw / sum(tw)
  msr <- function(V, mu) sqrt(2 * drop(t(mu) %*% solve(V, mu)))
  lg0 <- lo_minvar(V[1:K, 1:K]); lg1 <- lo_minvar(V); lt0 <- lo_tangency(V[1:K, 1:K], mu[1:K]); lt1 <- lo_tangency(V, mu)
  c(gmv_vol_without = pf_vol(g0, V[1:K, 1:K]), gmv_vol_with = pf_vol(g1, V), gmv_weight_cognac = unname(g1[K + 1]),
    tangency_weight_cognac = unname(tw[K + 1]), max_sharpe_without = msr(V[1:K, 1:K], mu[1:K]), max_sharpe_with = msr(V, mu),
    lo_gmv_vol_without = pf_vol(lg0, V[1:K, 1:K]), lo_gmv_vol_with = pf_vol(lg1, V), lo_gmv_weight_cognac = lg1[K + 1],
    lo_tangency_weight_cognac = lt1[K + 1], lo_max_sharpe_without = pf_sharpe(lt0, V[1:K, 1:K], mu[1:K]),
    lo_max_sharpe_with = pf_sharpe(lt1, V, mu))
}
span_dec <- function(level, from = "2015S1", to = "2026S1") {
  z <- span_in(level, from, to); ex <- z$EX[, "cognac"]; EF <- z$EX[, SPAN_ASSETS]; n <- length(ex); K <- ncol(EF)
  u <- lm(ex ~ EF); r1 <- lm(ex ~ 0 + EF); r2 <- lm(I(ex - EF[, K]) ~ 0 + I(EF[, -K] - EF[, K])); ssr <- function(o) sum(resid(o)^2)
  F1 <- (ssr(r1) - ssr(u)) / (ssr(u) / (n - K - 1)); F2 <- (ssr(r2) - ssr(r1)) / (ssr(r1) / (n - K))
  c(alpha = 200 * unname(coef(u)[1]), delta = 1 - sum(coef(u)[-1]), p_alpha = pf(F1, 1, n - K - 1, lower.tail = FALSE),
    p_delta_given_alpha = pf(F2, 1, n - K, lower.tail = FALSE), port_stats(z$R, z$EX))
}
SPAN <- t(sapply(COG[1:3], span_dec))
## block bootstrap of the portfolio statistics (paired semi-annual returns, blocks of two semesters, 1,000 draws)
PORT_BOOT <- do.call(rbind, lapply(names(COG)[1:3], function(nm) {
  z <- span_in(COG[[nm]]); n <- nrow(z$R); set.seed(2028)
  bs <- t(replicate(1000, { i <- circ(n, 2); port_stats(z$R[i, ], z$EX[i, ]) }))
  d_lo <- bs[, "lo_max_sharpe_with"] - bs[, "lo_max_sharpe_without"]; d_gmv <- bs[, "gmv_vol_with"] - bs[, "gmv_vol_without"]
  data.frame(series = nm, share_lo_tangency_weight_positive = mean(bs[, "lo_tangency_weight_cognac"] > 0, na.rm = TRUE),
             lo_tangency_weight_q975 = unname(quantile(bs[, "lo_tangency_weight_cognac"], .975, na.rm = TRUE)),
             lo_sharpe_gain_median = median(d_lo, na.rm = TRUE), lo_sharpe_gain_q975 = unname(quantile(d_lo, .975, na.rm = TRUE)),
             gmv_vol_change_median = median(d_gmv), gmv_vol_change_q025 = unname(quantile(d_gmv, .025)), gmv_vol_change_q975 = unname(quantile(d_gmv, .975)))
}))
## long-only efficient frontiers with and without the Cognac 100 (Figure 6)
frontier <- function(R, EX, npts = 60) {
  V <- cov(R); mu <- colMeans(EX); lo <- sum(lo_minvar(V) * mu); hi <- max(mu)
  t(sapply(seq(lo, hi, length.out = npts), function(tg) { w <- tryCatch(lo_minvar(V, mu, tg), error = function(e) rep(NA, ncol(V)))
    c(target = 200 * tg, vol = if (anyNA(w)) NA else pf_vol(w, V), w) }))
}
zC <- span_in(COG[[1]])
FRONT <- list(without = frontier(zC$R[, SPAN_ASSETS], zC$EX[, SPAN_ASSETS]), with = frontier(zC$R, zC$EX))
## ---- 8.3c benchmark return concept: total-return vs price indices, 2015S1-2026S1
PRICE_TR <- mk(list("MSCI World (net return)" = BS_mean[, "MSCI World"], "MSCI World (price index)" = BS_mean[, "MSCI World (price index)"],
                    "S&P 500 (total return)" = BS_mean[, "S&P 500"], "S&P 500 (price index)" = BS_mean[, "S&P 500 (price index)"]),
               BS_mean)[, c("trend", "geo_annual", "vol", "sharpe")]
SD_PRICE <- rbind("Cognac 100 vs MSCI World (net return)" = sharpe_diff(COG[[1]], BS_mean[, "MSCI World"], RF_S),
                  "Cognac 100 vs MSCI World (price index)" = sharpe_diff(COG[[1]], BS_mean[, "MSCI World (price index)"], RF_S))
## ---- 8.4 Table 7: alternative indices, 2015S1-2026S1 (trend, geometric return, volatility, correlation, level, adj. R2)
tpd_r2 <- function(d, per = "perS", house = TRUE, w = NULL) {
  pers <- per_order(d[[per]])
  X <- dummies(factor(d$Cle_produit, levels = srt(d$Cle_produit)))
  if (!isFALSE(house)) X <- cbind(X, sale_X(d, full = !identical(house, "only")))
  X <- cbind(X, Matrix(d$lvol - mean(d$lvol), ncol = 1, sparse = TRUE), dummies(factor(d[[per]], levels = pers), TRUE))
  y <- d$lp; ww <- if (is.null(w)) rep(1, length(y)) else w; Xs <- as.matrix(Diagonal(x = sqrt(ww)) %*% X)
  q <- qr(Xs); es <- qr.resid(q, y * sqrt(ww))           # exact least squares, aliased columns dropped
  yb <- sum(ww * y) / sum(ww); n <- length(y); p <- q$rank
  1 - (sum(es^2) / (n - p)) / (sum(ww * (y - yb)^2) / (n - 1))
}
t7 <- function(x, base, r2 = NA) {
  x <- x[rownames(S)]; names(x) <- rownames(S); m <- metrics(x, RF_S)
  rb <- diff(log(win(base, "2015S1", "2026S1"))); rx <- diff(log(win(x, "2015S1", "2026S1")))[names(rb)]
  c(trend = m[["trend"]], geo = m[["geo_annual"]], vol = m[["vol"]], corr_baseline = cor(rx, rb, use = "complete.obs"),
    level_2026S1 = unname(x["2026S1"]), adj_r2 = unname(r2))
}
yrD <- as.integer(format(D$date, "%Y")); yrH <- as.integer(format(Hk$date, "%Y"))
dC0 <- D[D$Cle_produit %in% B, ]; dH0 <- Hk[Hk$Cle_produit %in% HB, ]
k80 <- RK$Cle_produit[1:80]; k120 <- RK$Cle_produit[1:120]
kH <- function(ly) rank_keys(Hk[yrH <= ly, ], "perS")$Cle_produit[1:100]
prem <- function(d) { d$lp <- lp_prem[d$.row]; d }
cellk <- function(d) { d$Cle_produit <- d$cell; d }
C0 <- S[, "Cognac 100 (EW)"]; H0 <- S[, "Heritage 100"]
## robust estimation of equation (1): Huber M-estimator by iteratively reweighted least squares (k = 1.345, scale = MAD of
## residuals). Implausible prices are removed upstream (Table 1); remaining large residuals are down-weighted, not dropped.
tpd_huber <- function(d, per, k = 1.345, maxit = 100, tol = 1e-8) {
  pers <- per_order(d[[per]])
  P <- dummies(factor(d$Cle_produit, levels = srt(d$Cle_produit)))
  X <- cbind(P, Matrix(d$lvol - mean(d$lvol), ncol = 1, sparse = TRUE), dummies(factor(d[[per]], levels = pers), TRUE), sale_X(d))
  y <- d$lp; w <- rep(1, length(y)); b0 <- NULL
  solve_w <- function(w) { Xs <- Diagonal(x = sqrt(w)) %*% X; ys <- y * sqrt(w)
    tryCatch(as.numeric(solve(forceSymmetric(crossprod(Xs)), crossprod(Xs, ys))), error = function(e) {
      Xd <- as.matrix(Xs); q <- qr(Xd); keep <- sort(q$pivot[seq_len(q$rank)]); bb <- rep(0, ncol(Xd))
      bb[keep] <- qr.coef(qr(Xd[, keep, drop = FALSE]), ys); bb }) }
  for (it in 1:maxit) {
    b <- solve_w(w); r <- y - as.numeric(X %*% b); s <- mad(r)                  # mad(): 1.4826 x median absolute deviation
    w <- pmin(1, k / pmax(abs(r / s), 1e-12))
    if (!is.null(b0) && max(abs(b - b0)) < tol) break
    b0 <- b
  }
  list(index = setNames(100 * exp(c(0, b[ncol(P) + 1 + seq_len(length(pers) - 1)])), pers), w = w, it = it)
}
HUB <- list(C = tpd_huber(dC0, "perS"), H = tpd_huber(dH0, "perS"))
## value weights fixed before the returns measured: each product's value sold in 2015-2016 (first year sold from 2015 if
## none), as for the strata composites; the baseline value-weighted index uses each product's value over 2006-2026
yyC <- as.integer(format(dC0$date, "%Y"))
v_fix <- sapply(B, function(k) { i <- dC0$Cle_produit == k; j <- i & yyC %in% 2015:2016
  if (any(j)) sum(dC0$Prix_bouteille_eur[j]) else sum(dC0$Prix_bouteille_eur[i & yyC == min(yyC[i & yyC >= 2015])]) })
w_fix <- unname(v_fix[dC0$Cle_produit] / as.numeric(table(dC0$Cle_produit)[dC0$Cle_produit]))
VW_FIX <- rebase(tpd(dC0, "perS", w_fix), b16)
HUB_diag <- data.frame(index = c("Cognac 100", "Heritage 100"), lots = c(nrow(dC0), nrow(dH0)),
                       share_downweighted = sapply(HUB, function(z) mean(z$w < 1)), share_weight_below_half = sapply(HUB, function(z) mean(z$w < 0.5)),
                       mean_weight = sapply(HUB, function(z) mean(z$w)), iterations = sapply(HUB, `[[`, "it"), row.names = NULL)
R7 <- list(
  "Cognac 100 (baseline)"                        = t7(C0, C0, tpd_r2(dC0)),
  "Basket of 80 products"                        = t7(rebase(run(k80, "perS"), b16), C0, tpd_r2(D[D$Cle_produit %in% k80, ])),
  "Basket of 120 products"                       = t7(rebase(run(k120, "perS"), b16), C0, tpd_r2(D[D$Cle_produit %in% k120, ])),
  "Basket ranked on 2006-2018 sales"             = t7(sel[["Cognac 100 ranked on 2006-2018"]]$idx, C0, tpd_r2(D[D$Cle_produit %in% sel[["Cognac 100 ranked on 2006-2018"]]$keys, ])),
  "Basket ranked on 2006-2020 sales"             = t7(sel[["Cognac 100 ranked on 2006-2020"]]$idx, C0, tpd_r2(D[D$Cle_produit %in% sel[["Cognac 100 ranked on 2006-2020"]]$keys, ])),
  "No sale-condition effects"                     = t7(rebase(run(B, "perS", house = FALSE), b16), C0, tpd_r2(dC0, house = FALSE)),
  "Auction-house effects only"                    = t7(rebase(run(B, "perS", house = "only"), b16), C0, tpd_r2(dC0, house = "only")),
  "Value-weighted"                               = t7(S[, "Cognac 100 (VW)"], C0, tpd_r2(dC0, w = ave(dC0$Prix_bouteille_eur, dC0$Cle_produit, FUN = mean))),
  "Value-weighted, weights fixed on 2015-2016 sales" = t7(VW_FIX, C0, tpd_r2(dC0, w = w_fix)),
  "Prices including buyer's premium"             = t7(ROB[["Cognac 100, premium-inclusive prices"]][[1]], C0, tpd_r2(prem(dC0))),
  "Lots with stated volume only"                 = t7(ROB[["Cognac 100, observed volumes only"]][[1]], C0, tpd_r2(dC0[dC0$Volume_inferred == 0, ])),
  "Huber M-estimator"                            = t7(rebase(HUB$C$index, b16), C0),
  "Product x sale-venue cells"                = t7(ROB[["Cognac 100, product x sale-venue cells"]][[1]], C0, tpd_r2(cellk(dC0), house = FALSE)),
  "Rolling window, 6 semesters"                  = t7(TV[["Cognac 100, rolling 6 semesters"]], C0),
  "Chained bilateral"                            = t7(TV[["Cognac 100, chained"]], C0),
  "Hedonic, liquid sub-sample (OLS)"             = t7(HS[, "Liquid OLS"], C0, DIAG[["Liquid OLS"]][["adj_R2"]]),
  "Hedonic, liquid sub-sample (FGLS)"            = t7(HS[, "Liquid FGLS"], C0, DIAG[["Liquid FGLS"]][["adj_R2"]]),
  "Hedonic, full base (OLS)"                     = t7(HS[, "Full base OLS"], C0, DIAG[["Full base OLS"]][["adj_R2"]]),
  "Hedonic, full base (FGLS)"                    = t7(HS[, "Full base FGLS"], C0, DIAG[["Full base FGLS"]][["adj_R2"]]),
  "Mean price per litre"                         = t7(COMP[["Cognac 100, mean price"]], C0),
  "Median price per litre"                       = t7(COMP[["Cognac 100, median price"]], C0),
  "Heritage 100 (baseline)"                      = t7(H0, H0, tpd_r2(dH0)),
  "H: basket ranked on 2006-2018 sales"          = t7(sel[["Heritage 100 ranked on 2006-2018"]]$idx, H0, tpd_r2(Hk[Hk$Cle_produit %in% kH(2018), ])),
  "H: basket ranked on 2006-2020 sales"          = t7(sel[["Heritage 100 ranked on 2006-2020"]]$idx, H0, tpd_r2(Hk[Hk$Cle_produit %in% kH(2020), ])),
  "H: no sale-condition effects"                 = t7(rebase(run(HB, "perS", house = FALSE, data = Hk), b16), H0, tpd_r2(dH0, house = FALSE)),
  "H: auction-house effects only"                 = t7(rebase(run(HB, "perS", house = "only", data = Hk), b16), H0, tpd_r2(dH0, house = "only")),
  "H: prices including buyer's premium"          = t7(ROB[["Heritage 100, premium-inclusive prices"]][[1]], H0, tpd_r2(prem(dH0))),
  "H: lots with stated volume only"              = t7(ROB[["Heritage 100, observed volumes only"]][[1]], H0, tpd_r2(dH0[dH0$Volume_inferred == 0, ])),
  "H: Huber M-estimator"                         = t7(rebase(HUB$H$index, b16), H0),
  "H: product x sale-venue cells"             = t7(ROB[["Heritage 100, product x sale-venue cells"]][[1]], H0, tpd_r2(cellk(dH0), house = FALSE)),
  "H: rolling window, 6 semesters"               = t7(TV[["Heritage 100, rolling 6 semesters"]], H0),
  "H: chained bilateral"                         = t7(TV[["Heritage 100, chained"]], H0),
  "H: hedonic, heritage sub-sample (OLS)"        = t7(HS[, "Heritage OLS"], H0, DIAG[["Heritage OLS"]][["adj_R2"]]),
  "H: hedonic, heritage sub-sample (FGLS)"       = t7(HS[, "Heritage FGLS"], H0, DIAG[["Heritage FGLS"]][["adj_R2"]]),
  "H: mean price per litre"                      = t7(COMP[["Heritage 100, mean price"]], H0),
  "H: median price per litre"                    = t7(COMP[["Heritage 100, median price"]], H0))
TAB7 <- do.call(rbind, R7)
TAB8 <- t(sapply(c("Full base", "Liquid", "Heritage"), function(n) {
  g <- DIAG[[paste(n, "OLS")]]; d <- prep(samples[[n]]); o <- lm(as.formula(paste("lp ~ perS +", RHS)), d)
  q <- cut(fitted(o), quantile(fitted(o), 0:5 / 5), include.lowest = TRUE, labels = FALSE); v <- tapply(residuals(o)^2, q, mean)
  c(N = g[["N"]], adj_R2 = g[["adj_R2"]], resid_sd = sqrt(sum(residuals(o)^2) / o$df.residual), BP_LM = g[["Breusch_Pagan_LM"]],
    BP_p = g[["BP_p"]], var_q1 = v[[1]], var_q5 = v[[5]], var_max = max(v), q_max = unname(which.max(v))) }))
## ---- 8.4b pooling test (Online Appendix A): residual variance of heritage lots in the pooled and in their own model;
##      Chow test of common coefficients across the liquid, heritage and residual markets
dP <- prep(U); fP <- as.formula(paste("lp ~ perS +", RHS)); oP <- lm(fP, dP); eP <- residuals(oP)
ownP <- lapply(c("liquid", "heritage", "other"), function(s) lm(fP, prep(U[U$seg == s, ])))
rssP <- sum(eP^2); rssS <- sum(sapply(ownP, function(m) sum(residuals(m)^2))); kP <- oP$rank; kS <- sum(sapply(ownP, `[[`, "rank")); nP <- length(eP)
FcP <- ((rssP - rssS) / (kS - kP)) / (rssS / (nP - kS))
POOL <- data.frame(heritage_mse_pooled = mean(eP[dP$seg == "heritage"]^2), heritage_mse_own = mean(residuals(ownP[[2]])^2),
                   chow_F = FcP, df1 = kS - kP, df2 = nP - kS, p = pf(FcP, kS - kP, nP - kS, lower.tail = FALSE))
rm(oP, ownP, eP)
## ---- 8.5 Appendix C: index values, HC1 standard errors and bootstrap bands
APPC <- data.frame(period = rownames(S),
  C_index = S[, "Cognac 100 (EW)"], C_se = SE_C$se[match(rownames(S), SE_C$period)],
  C_lo95 = BAND_C$lo95, C_hi95 = BAND_C$hi95, C_n = SE_C$n[match(rownames(S), SE_C$period)],
  H_index = S[, "Heritage 100"], H_se = SE_H$se[match(rownames(S), SE_H$period)], H_lo95 = BAND_H$lo95, H_hi95 = BAND_H$hi95,
  H_n = SE_H$n[match(rownames(S), SE_H$period)], row.names = NULL)
## ---- 8.6 Online Appendix E: price definition by platform (share of lots whose published price includes the buyer's premium)
PLAT <- do.call(rbind, lapply(split(D, D$auction_house), function(d) {
  p <- d$premium_pct[!is.na(d$premium_pct) & d$premium_pct > 0]
  data.frame(platform = d$auction_house[1], lots = nrow(d), currency = paste(names(sort(table(d$Currency), decreasing = TRUE)), collapse = ", "),
             share_premium_included = 100 * length(p) / nrow(d), premium_median = if (length(p)) median(p) else NA,
             premium_min = if (length(p)) min(p) else NA, premium_max = if (length(p)) max(p) else NA) }))
PLAT <- PLAT[order(-PLAT$lots), ]
STRK <- do.call(rbind, lapply(names(KS), function(k) data.frame(k = k, stratum = rownames(KS[[k]]$tab), KS[[k]]$tab, row.names = NULL)))
STRK$n_products <- NA; STRK$min_eur_l <- NA; STRK$max_eur_l <- NA
for (k in names(KS)) { i <- STRK$k == k & grepl("^A", STRK$stratum); STRK$n_products[i] <- as.integer(KS[[k]]$n)
  STRK$min_eur_l[i] <- sapply(KS[[k]]$range, `[`, 1); STRK$max_eur_l[i] <- sapply(KS[[k]]$range, `[`, 2) }
## ---- 8.7 quarterly indices: volatility, autocorrelation and seasonality (Section 6.3)
season <- function(x) {
  x <- x[grepl("Q", names(x)) & !is.na(x)]; l <- log(x); r <- diff(l); n <- length(r)
  q <- factor(substr(names(r), 6, 6)); ql <- factor(substr(names(l), 6, 6)); tt <- seq_along(l)
  dev <- residuals(lm(l ~ tt)); fit_q <- lm(dev ~ ql)
  r_ds <- diff(l - (fitted(lm(l ~ tt + ql)) - fitted(lm(l ~ tt))))
  c(vol_q = 100 * sd(r) * 2, ar1_q = unname(coef(lm(r[-1] ~ r[-n]))[2]),
    p_quarter_returns = anova(lm(r ~ 1), lm(r ~ q))[2, "Pr(>F)"],
    p_quarter_level = anova(lm(dev ~ 1), fit_q)[2, "Pr(>F)"],
    ar1_deseasonalised = unname(coef(lm(r_ds[-1] ~ r_ds[-n]))[2]))
}
FREQ <- rbind("Cognac 100, unweighted" = season(IQ$S[, "Cognac 100 (EW)"]), "Cognac 100, value-weighted" = season(IQ$S[, "Cognac 100 (VW)"]))
HED_LONG <- suppressWarnings(t(sapply(colnames(HS), function(n) { m <- metrics(HS[, n], RF_S, from = "2006S1"); c(trend_2006 = m[["trend"]], trend_2007 = metrics(HS[, n], RF_S, from = LR_FROM)[["trend"]]) })))
## =====================================================================================
## 9. Figures 1-6 (PNG, 300 dpi, out/fig*.png)
## =====================================================================================
COL <- c(dark = "#5C3A1E", mid = "#B07A3B", light = "#D9B98A", grey = "#BDBDBD", msci = "#2F5D8A", gold = "#B39B00",
         wine = "#8B3A3A", whisky = "#4F7F4F")
tm <- function(p) { y <- as.integer(substr(p, 1, 4)); h <- substr(p, 5, 5); k <- as.integer(substr(p, 6, 6))
  ifelse(h == "S", y + (k - 0.5) / 2, y + (k - 0.5) / 4) }
png_open <- function(f, w = 6.5, h = 3.1) { png(file.path("out", f), width = w, height = h, units = "in", res = 300, family = "serif", pointsize = 9)
  par(mar = c(5.2, 4.2, 0.8, 0.8), mgp = c(2.6, 0.6, 0), tcl = -0.3, las = 1, bty = "l", xpd = FALSE) }
leg_below <- function(...) { par(xpd = NA); legend("bottom", inset = c(0, -0.36), bty = "n", horiz = FALSE, ...); par(xpd = FALSE) }
## Figure 1: lots per year by family
fam <- ifelse(D$Famille %in% c("Core", "Prestige", "Heritage"), D$Famille, "Other")
LOTS <- table(factor(fam, levels = c("Core", "Prestige", "Heritage", "Other")), as.integer(format(D$date, "%Y")))
png_open("fig1_lots_per_year.png")
bp <- barplot(LOTS, col = COL[c("dark", "mid", "light", "grey")], border = NA, space = 0.25, ylab = "Lots", ylim = c(0, 3300), axes = FALSE, names.arg = rep("", ncol(LOTS)))
axis(2, at = seq(0, 3000, 500)); axis(1, at = bp[seq(1, ncol(LOTS), 2)], labels = colnames(LOTS)[seq(1, ncol(LOTS), 2)])
text(tail(bp, 1), sum(LOTS[, ncol(LOTS)]) + 110, "Jan\u2013Jun", cex = 0.8, col = "grey30")
leg_below(legend = rownames(LOTS), fill = COL[c("dark", "mid", "light", "grey")], border = NA, ncol = 4)
dev.off()
## Figure 2: cognac indices and benchmarks from the start of the long-run window (2007S2), log scale
F2 <- cbind("Cognac 100" = S[, "Cognac 100 (EW)"], "Heritage 100" = S[, "Heritage 100"],
            "MSCI World (net return)" = BS_mean[rownames(S), "MSCI World"], "Gold" = BS_mean[rownames(S), "Gold"],
            "Fine wine (Liv-ex 1000)" = BS_mean[rownames(S), "Fine wine (Liv-ex 1000)"], "Rare whisky (RW Icon 100)" = BS_mean[rownames(S), "Rare whisky (RW Icon 100)"])
for (j in 3:6) F2[, j] <- rebase(F2[, j], b16)
F2 <- F2[rownames(F2) >= LR_FROM, ]
x <- tm(rownames(F2)); st2 <- list(c(COL["dark"], 1, 2), c(COL["mid"], 1, 2), c(COL["msci"], 2, 1.1), c(COL["gold"], 2, 1.1), c(COL["wine"], 3, 1.3), c(COL["whisky"], 3, 1.3))
png_open("fig2_indices_benchmarks.png", h = 3.3)
plot(range(x), c(20, 420), log = "y", type = "n", xlab = "", ylab = "Index (2016 = 100, log scale)", axes = FALSE)
rect(min(x) - 0.1, 15, 2015, 500, col = "grey93", border = NA); text(min(x) + 0.2, 360, "thin market", adj = 0, col = "grey40")
for (j in 6:1) lines(x, F2[, j], col = st2[[j]][1], lty = as.integer(st2[[j]][2]), lwd = as.numeric(st2[[j]][3]))
axis(2, at = c(25, 50, 100, 200, 400)); axis(1, at = seq(2008, 2026, 2))
leg_below(legend = colnames(F2), col = sapply(st2, `[`, 1), lty = sapply(st2, function(z) as.integer(z[2])), lwd = sapply(st2, function(z) as.numeric(z[3])), ncol = 3)
dev.off()
## Figure 3: Cognac 100 and Heritage 100 with 95% bootstrap bands, 2015-2026
post <- rownames(S)[rownames(S) >= "2015S1"]; xs <- tm(post)
qC <- IQ$S[grepl("Q", rownames(IQ$S)), "Cognac 100 (EW)"]
png(file.path("out", "fig3_bands.png"), width = 6.5, height = 5.4, units = "in", res = 300, family = "serif", pointsize = 9)
par(mfrow = c(2, 1), mar = c(2.2, 4.2, 1.6, 0.8), oma = c(3.4, 0, 0, 0), mgp = c(2.6, 0.6, 0), tcl = -0.3, las = 1, bty = "l")
panel <- function(bd, y, ttl, quarterly = NULL, ylim) {
  b <- bd[bd$period %in% post, ]
  plot(range(c(xs, 2026.6)), ylim, type = "n", xlab = "", ylab = "Index (2016 = 100)", axes = FALSE)
  mtext(ttl, side = 3, adj = 0, line = 0.3, font = 3)
  polygon(c(xs, rev(xs)), c(b$lo95, rev(b$hi95)), col = adjustcolor(COL["light"], 0.6), border = NA)
  abline(h = 100, col = "grey60", lty = 3)
  if (!is.null(quarterly)) lines(tm(names(quarterly)), quarterly, col = "grey55", lwd = 0.9, type = "o", pch = 16, cex = 0.35)
  lines(xs, y[post], col = COL["dark"], lwd = 2, type = "o", pch = 16, cex = 0.55)
  axis(2); axis(1, at = 2015:2026)
}
panel(BAND_C, S[, "Cognac 100 (EW)"], "(a) Cognac 100", qC, c(78, 135))
panel(BAND_H, S[, "Heritage 100"], "(b) Heritage 100", NULL, c(55, 160))
par(xpd = NA)
legend("bottom", inset = c(0, -0.47), bty = "n", ncol = 3, legend = c("Semi-annual index", "95% bootstrap band", "Quarterly index (Cognac 100)"),
       col = c(COL[["dark"]], NA, "grey55"), lwd = c(2, NA, 0.9), pch = c(16, NA, 16), pt.cex = c(0.6, NA, 0.4),
       fill = c(NA, adjustcolor(COL[["light"]], 0.6), NA), border = NA)
dev.off()
## Figure 4: Cognac 100 price strata, 2015-2026
F4 <- S[post, c(SLAB, "Cognac 100 (EW)")]
nst <- as.integer(table(lab_base)); nF <- ncol(F4)
png_open("fig4_strata.png")
plot(range(xs), range(F4, na.rm = TRUE), type = "n", xlab = "", ylab = "Index (2016 = 100)", axes = FALSE)
cl4 <- c(if (G_S == 2) c(COL["light"], COL["dark"]) else colorRampPalette(c(COL[["light"]], COL[["dark"]]))(G_S), "grey45")
for (j in 1:nF) lines(xs, F4[, j], col = cl4[j], lwd = if (j < nF) 1.6 else 1.1, lty = if (j < nF) 1 else 2)
axis(2); axis(1, at = 2015:2026)
eur <- function(x) formatC(round(x), format = "d", big.mark = ",")
leg_s <- sapply(seq_len(G_S), function(k) { r <- rg[[k]]
  paste0("A", k - 1, ": ", if (k == 1) paste0("\u2264 \u20ac", eur(r[2]), "/l") else if (k == G_S) paste0("\u2265 \u20ac", eur(r[1]), "/l")
         else paste0("\u20ac", eur(r[1]), "\u2013", eur(r[2]), "/l"), " (", nst[k], " products)") })
leg_below(legend = c(leg_s, "Cognac 100"), col = cl4, lwd = c(rep(1.6, G_S), 1.1), lty = c(rep(1, G_S), 2), ncol = 2)
dev.off()
## Figure 5: from the measured to the earned return (waterfall), % a year
# Shows: From measured to earned return: waterfall, steps across, return (% a year) up, unweighted and value-weighted Cognac 100. Trend 3.6 from 2007, 0.5 from 2015, -0.9 value-weighted, -3.7 net of fees, -6.4 real.
# Methods: fig5_cascade.png
# 1. Trend return (annualised slope of the log index) of the unweighted Cognac 100 over 2007S2-2026S1.
# 2. Same trend over 2015S1-2026S1, then for the value-weighted Cognac 100.
# 3. Net of a 20% buyer's premium and a 10% seller's commission over a ten-year holding (formula of Online Appendix F.4).
# 4. Same net return on the value-weighted index deflated by the euro-area HICP (semester means).
# 5. Each bar runs from the previous level to the new one; labels give the level reached.
mns <- function(x) gsub("-", "\u2212", x, fixed = TRUE)
png_open("fig5_cascade.png", h = 2.8)
par(mar = c(3.4, 4.2, 0.8, 0.8))
yv <- CASCADE$return; nb <- length(yv)
yl <- range(c(0, yv)) + c(-0.6, 0.8)
plot(c(0.4, nb + 0.6), yl, type = "n", axes = FALSE, xlab = "", ylab = "Return (% a year)")
abline(h = 0, col = "grey50")
for (j in 1:nb) {
  if (j == 1) rect(j - 0.35, 0, j + 0.35, yv[1], col = COL["dark"], border = NA)
  else rect(j - 0.35, yv[j - 1], j + 0.35, yv[j], col = COL["mid"], border = NA)
  if (j < nb) segments(j + 0.35, yv[j], j + 0.65, yv[j], col = "grey60", lty = 3)
  text(j, if (yv[j] >= 0) yv[j] + 0.45 else yv[j] - 0.45, mns(formatC(yv[j], format = "f", digits = 1)), cex = 0.9)
}
yt <- pretty(yl); axis(2, at = yt, labels = mns(yt)); par(xpd = NA)
text(1:nb, yl[1] - 0.45, c("Cognac 100,\ntrend 2007\u20132026", "Start in\n2015", "Value\nweights",
                          "Auction fees\n(20% / 10%, 10 years)", "Inflation\n(HICP)"), cex = 0.85, adj = c(0.5, 1))
par(xpd = FALSE)
dev.off()
## Figure 6: long-only efficient frontiers of equities, bonds and gold, with and without the Cognac 100, 2015S1-2026S1,
## and the risk and return of the cognac indices under each measure
# Shows: Efficient frontiers without short sales: lines and points, volatility across, mean excess return up, equities, bonds, gold and eight cognac measures. Every cognac measure lies far below the frontier, mean excess return -4.7 to 0.3% a year.
# Changed: points added for the value-weighted Cognac 100, the three strata composites, strata A0 and A1 and the Heritage 100.
# Methods: fig6_frontier.png
# 1. Semi-annual log returns 2015S1-2026S1 of the MSCI World (net return), FTSE EuroBIG, gold and each cognac index.
# 2. Excess returns over the euro three-month rate; mean and volatility annualised (x2 and x sqrt(2)).
# 3. Minimum-variance portfolios under full investment and no short sales (quadprog) for 60 target returns.
# 4. Frontier of the three financial assets alone (solid) and with the unweighted Cognac 100 (dashed).
# 5. Points: each financial asset, and the Cognac 100 under each weighting, its two price strata and the Heritage 100.
PTS6 <- t(sapply(COG, function(l) { z <- span_in(l)
  c(vol = 100 * sqrt(2) * sd(z$R[, "cognac"]), mu = 200 * mean(z$EX[, "cognac"])) }))
LAB6 <- c("Cognac 100, unweighted" = "Cognac 100, unweighted", "Cognac 100, value-weighted" = "Cognac 100, value-weighted",
          "Heritage 100" = "Heritage 100", "Stratum A0" = "Stratum A0 (\u2264 \u20ac258/l)",
          "Stratum A1" = "Stratum A1 (\u2265 \u20ac289/l)", "Composite, equal weights" = "Composite, equal weights",
          "Composite, count weights" = "Composite, count weights", "Composite, value weights" = "Composite, value weights")
PCH6 <- c(16, 18, 15, 2, 6, 1, 0, 5); names(PCH6) <- names(LAB6)
COL6 <- c(COL[["dark"]], COL[["dark"]], COL[["mid"]], COL[["mid"]], COL[["mid"]], COL[["dark"]], COL[["dark"]], COL[["dark"]])
names(COL6) <- names(LAB6)
## label side: measures on the left of the cloud of cognac points are labelled on the left, the others on the right
SIDE6 <- c("Cognac 100, unweighted" = 4, "Cognac 100, value-weighted" = 2, "Heritage 100" = 3, "Stratum A0" = 4,
           "Stratum A1" = 4, "Composite, equal weights" = 2, "Composite, count weights" = 2, "Composite, value weights" = 4)
png_open("fig6_frontier.png", h = 3.9); par(mar = c(6.0, 4.2, 0.8, 0.8))
fw <- FRONT$without; fc <- FRONT$with
pts <- cbind(vol = 100 * sqrt(2) * apply(zC$R[, SPAN_ASSETS], 2, sd), mu = 200 * colMeans(zC$EX[, SPAN_ASSETS]))
plot(NA, xlim = c(3.8, 18.2), ylim = c(-6.2, 12.6), xlab = "Volatility (% a year)", ylab = "Mean excess return (% a year)",
     axes = FALSE)
lines(fw[, "vol"], fw[, "target"], col = COL["msci"], lwd = 2)
lines(fc[, "vol"], fc[, "target"], col = COL["dark"], lwd = 1.4, lty = 2)
points(pts[, "vol"], pts[, "mu"], pch = 16, col = c(COL["msci"], "grey40", COL["gold"]))
text(pts[, "vol"], pts[, "mu"], c("MSCI World", "Euro bonds", "Gold"), pos = 4, cex = 0.85)
## labels in two columns beside the cloud of cognac points, in the order of the mean return, joined by thin leaders
for (sd_ in c(2, 4)) {
  k <- names(SIDE6)[SIDE6 == sd_]; k <- k[order(-PTS6[k, "mu"])]
  xl <- if (sd_ == 2) 8.7 else 13.2
  yl <- if (sd_ == 2) c(-1.6, -2.9, -4.2)[seq_along(k)] else c(-0.8, -2.1, -3.9, -5.3)[seq_along(k)]
  for (j in seq_along(k)) {
    x0 <- PTS6[k[j], "vol"] + if (sd_ == 2) -0.15 else 0.15
    segments(x0, PTS6[k[j], "mu"], xl + if (sd_ == 2) 0.1 else -0.1, yl[j], col = "grey55", lwd = 0.6)
    text(xl, yl[j], LAB6[[k[j]]], adj = c(if (sd_ == 2) 1 else 0, 0.5), cex = 0.85)
  }
}
k <- "Heritage 100"; text(PTS6[k, "vol"], PTS6[k, "mu"], LAB6[[k]], pos = 3, cex = 0.85)
points(PTS6[, "vol"], PTS6[, "mu"], pch = PCH6[rownames(PTS6)], col = COL6[rownames(PTS6)], lwd = 1.3,
       cex = ifelse(rownames(PTS6) == "Cognac 100, value-weighted", 1.4, 1.05))
axis(1); yt <- axTicks(2); axis(2, at = yt, labels = mns(yt))
par(xpd = NA)                                        # taller plot than the other figures: smaller inset than leg_below()
legend("bottom", inset = c(0, -0.30), bty = "n", legend = c("Equities, bonds and gold", "With the Cognac 100 (unweighted)"),
       col = c(COL[["msci"]], COL[["dark"]]), lwd = c(2, 1.4), lty = c(1, 2), ncol = 2)
par(xpd = FALSE)
dev.off()
FIGDATA <- list(fig1 = data.frame(year = colnames(LOTS), t(unclass(LOTS)), check.names = FALSE),
                fig2 = data.frame(period = rownames(F2), round(F2, 4), check.names = FALSE),
                fig3 = data.frame(APPC[APPC$period >= "2015S1", c("period", "C_index", "C_lo95", "C_hi95", "H_index", "H_lo95", "H_hi95")]),
                fig3q = data.frame(quarter = names(qC), cognac100_quarterly = round(qC, 4)),
                fig4 = data.frame(period = post, round(F4, 4), check.names = FALSE),
                fig5 = CASCADE,
                fig6 = rbind(data.frame(set = "equities, bonds and gold", FRONT$without[, c("target", "vol")]),
                             data.frame(set = "with the Cognac 100", FRONT$with[, c("target", "vol")]),
                             data.frame(set = paste("point:", c(rownames(pts), rownames(PTS6))),
                                        target = c(pts[, "mu"], PTS6[, "mu"]), vol = c(pts[, "vol"], PTS6[, "vol"]))))
## =====================================================================================
## 10. Export: one CSV per exhibit (out/) and the supplementary workbook written by the script
## =====================================================================================
r4 <- function(M) { M <- as.data.frame(M, check.names = FALSE); num <- sapply(M, is.numeric); M[num] <- lapply(M[num], round, 4); M }
tabdf <- function(M, first = "series") data.frame(setNames(list(rownames(M)), first), r4(M), check.names = FALSE, row.names = NULL)
ciT <- function(M, conv) data.frame(convention = conv, stat = rownames(ci(M)), r4(ci(M)), row.names = NULL)
EX <- list(
  "S1_index_semiannual"     = data.frame(period = rownames(IS$S), r4(IS$S), check.names = FALSE),
  "S2_index_quarterly"      = data.frame(period = rownames(IQ$S), r4(IQ$S), check.names = FALSE),
  "S3_hedonic_semiannual"   = data.frame(period = rownames(HS), r4(HS), check.names = FALSE),
  "S4_bench_mean"           = data.frame(period = rownames(BS_mean), r4(BS_mean), rf_semester = RF_S[rownames(BS_mean)], HICP = HICP_S[rownames(BS_mean)], check.names = FALSE),
  "S5_bench_end"            = data.frame(period = rownames(BS_end), r4(BS_end), check.names = FALSE),
  "T4_riskreturn_2015"      = tabdf(TAB4),
  "T5_riskreturn_2007"      = tabdf(TAB5),
  "T5b_sharpe_diff_2007"    = tabdf(SD5),
  "T6_diversification"      = tabdf(TAB6),
  "T6b_spanning_decomposition" = tabdf(SPAN),
  "F1_alternative_indices"  = tabdf(TAB7, "variant"),
  "F1d_huber_weights"       = r4(HUB_diag),
  "A2_hedonic_fit"          = tabdf(TAB8, "sample"),
  "A3_pooling_chow"         = r4(POOL),
  "A1_hedonic_diagnostics"  = data.frame(statistic = rownames(do.call(cbind, DIAG)), r4(do.call(cbind, DIAG)), check.names = FALSE),
  "A1_coef_full_base"       = r4(COEF[["Full base"]]),
  "A1_coef_liquid"          = r4(COEF[["Liquid"]]),
  "A1_coef_heritage"        = r4(COEF[["Heritage"]]),
  "B1_basket_size_precision" = r4(B1P),
  "E2a_bottling_premium"    = r4(E2A),
  "E2b_threshold_1960"      = r4(E2B[, c("T", "lots_before", "step", "slope", "F_step", "LR")]),
  "F7_comovement_classes"   = r4(LC_tab),
  "F7b_comovement_specs"    = data.frame(ari_best_sale_vs_house = round(LC_ari_specs, 4)),
  "F8_longrun_start_dates"  = r4(LR_START),
  "B2_basket_C100"          = cbind(rank = 1:100, RK[1:100, ], stratum = unname(strate[RK$Cle_produit[1:100]])),
  "B3_basket_H100"          = cbind(rank = 1:100, RKH[1:100, ]),
  "C1_index_values_bands"   = r4(APPC),
  "F2_price_definition"     = r4(PLAT),
  "F4_riskreturn_2015_end"  = tabdf(TAB4_end),
  "F4b_sharpe_diff_2015"    = data.frame(series = rownames(SD_mean), r4(SD_mean), r4(setNames(as.data.frame(SD_end), paste0(colnames(SD_end), "_end"))), check.names = FALSE),
  "F4c_sharpe_diff_2level"  = tabdf(SD2_tab, "test"),
  "F5_strata_alternatives"  = r4(STRK),
  "F5b_strata_BIC_ICL"      = data.frame(G = 1:6, BIC_E = BIC_all[, "E"], BIC_V = BIC_all[, "V"], ICL_E = ICL_all[, "E"], ICL_V = ICL_all[, "V"]),
  "F5c_strata_products"     = data.frame(baseline = lab_base, unequal_variances = lab_V, full_period = lab_full, median_2015_2016 = round(med_ante, 1), product = B, row.names = NULL),
  "F5d_strata_corr"         = { RS <- diff(log(F4[, seq_len(G_S), drop = FALSE])); data.frame(stratum = colnames(RS), r4(cor(RS)), n_returns = nrow(RS), check.names = FALSE) },
  "F6_net_of_fees"          = r4(NET),
  "F6b_real_returns"        = tabdf(REAL),
  "F3_fullchain_C100"       = rbind(ciT(CH_C_mean, "mean"), ciT(CH_C_end, "end")),
  "F3b_fullchain_H100"      = rbind(ciT(CH_H_mean, "mean"), ciT(CH_H_end, "end")),
  "S6_K50_window"           = tabdf(K50_cut),
  "S7_timevarying"          = data.frame(period = names(TV[[1]]), r4(do.call(cbind, TV)), check.names = FALSE),
  "S8_mean_median_index"    = data.frame(period = rownames(S), r4(sapply(COMP, function(x) x[rownames(S)])), check.names = FALSE),
  "S9_quarterly_seasonality"= tabdf(FREQ),
  "S10_hedonic_longrun"     = tabdf(HED_LONG),
  "Fig1_data" = FIGDATA$fig1, "Fig2_data" = FIGDATA$fig2, "Fig3_data" = r4(FIGDATA$fig3), "Fig3_quarterly" = FIGDATA$fig3q, "Fig4_data" = FIGDATA$fig4,
  "Fig5_data" = r4(FIGDATA$fig5), "Fig6_data" = r4(FIGDATA$fig6),
  "G1_gap_tests"            = r4(GAP),
  "G2_exante_2019_2026"     = tabdf(EXANTE),
  "G3_cascade_aside"        = r4(CASCADE_aside),
  "G4_implied_emotional_yield" = tabdf(EY),
  "G5_portfolio_bootstrap"  = r4(PORT_BOOT),
  "G6_price_vs_total_return" = tabdf(PRICE_TR),
  "G7_sharpe_diff_price"    = tabdf(SD_PRICE))
for (n in names(EX)) write.csv(EX[[n]], file.path("out", paste0(n, ".csv")), row.names = FALSE)
README <- data.frame(sheet = names(EX), content = c(
  "Semi-annual time-product dummy indices (2016 = 100): Cognac 100 EW/VW, price strata, Heritage 100, strata composites",
  "Quarterly indices from 2015 (semesters before), 2016 quarters = 100",
  "Hedonic time-dummy indices, semi-annual: full base, liquid, heritage; OLS and FGLS",
  "Benchmarks in EUR, semester mean of monthly values (baseline); euro 3-month rate per semester (FRED IR3TIB01EZM156N); euro-area HICP (FRED CP0000EZ19M086NEST)",
  "Benchmarks in EUR, end of semester (mean of the last month and the next; whisky month-end; art last quarter)",
  "Table 4: risk-return 2015S1-2026S1 (all statistics returned by metrics())",
  "Table 5: risk-return on the common window 2007S2-2026S1",
  "Section 5.3: Sharpe difference with the MSCI World, 2007S2-2026S1",
  "Table 6: correlations, betas (contemporaneous; sum of lag 0 and lag 1), Jensen alpha, Huberman-Kandel spanning test",
  "Section 5.5: step-down spanning tests (Kan-Zhou) and minimum-variance / tangency portfolios of MSCI World and gold with and without cognac, 2015S1-2026S1",
  "Online Appendix Table F1: alternative indices 2015S1-2026S1: trend, geometric return, volatility, correlation with baseline, 2026S1 level, adjusted R2",
  "Huber M-estimation of equation (1): share of sales down-weighted, mean weight, iterations",
  "Appendix Table A2: hedonic models, fit and heteroscedasticity",
  "Online Appendix A text: residual variance of heritage lots, pooled vs own model; Chow test across markets",
  "Appendix Table A1: hedonic diagnostics (N, adj. R2, Durbin-Watson, Breusch-Pagan, residual moments, Jarque-Bera)",
  "Appendix Table A1: coefficients, full base (OLS with HC1 s.e., FGLS)", "Appendix Table A1: coefficients, liquid", "Appendix Table A1: coefficients, heritage",
  "Appendix Table B1 (precision columns): volatility, correlation with N = 100 and trend of baskets of N products, 2015S1-2026S1",
  "Online Appendix Table E2, panel A: premium by bottling decade within reference (non-vintage lots, references with >= 2 bottling periods)",
  "Online Appendix Table E2, panel B: threshold regression (Hansen 2000) on lots with a stated bottling decade",
  "Online Appendix F: co-movement classes, 12 random starts, with and without country/format effects (class 1 = rising class)",
  "Online Appendix F: agreement (adjusted Rand index) between the best partitions with and without country/format effects",
  "Online Appendix F: long-run returns to 2026S1 by starting semester (2007S1-2010S1), with the sales of each basket in the start semester",
  "Appendix Table B2: Cognac 100 basket", "Appendix Table B3: Heritage 100 basket",
  "Appendix Table C1: index values, HC1 s.e. of the log index relative to the base (2016), 95% bootstrap band, sales",
  "Online Appendix Table F2: price definition by platform (share of lots whose published price includes the buyer's premium)",
  "Online Appendix Table F4: risk-return with benchmarks at end of semester",
  "Online Appendix Table F4: Sharpe difference with the MSCI World, circular block bootstrap (L = 2, 5,000 draws), both dating conventions",
  "Online Appendix Table F4: Sharpe difference, two-level bootstrap (transactions within periods x circular blocks of periods, 1,000 draws)",
  "Online Appendix Table F5: price strata, baseline mixture (2015-2016 median prices, BIC) vs unequal variances and full-period prices",
  "Online Appendix Table F5: BIC and ICL of the price-level mixture, equal (E) and unequal (V) variances",
  "Online Appendix Table F5: stratum of each product (baseline, unequal variances, full-period prices) and 2015-2016 median price per litre",
  "Section 5.4: correlations of semi-annual stratum returns, 2015S1-2026S1",
  "Online Appendix Table F6: net annual returns after buyer's premium and seller's commission by holding period; break-even gross return",
  "Online Appendix Table F6: real returns (euro-area HICP)",
  "Online Appendix Table F3: full-chain bootstrap (1,000 draws of transactions within periods), Cognac 100",
  "Online Appendix Table F3: full-chain bootstrap, Heritage 100",
  "Section 5.2: Hagerty K50 with and without 2026S1, K500",
  "Online Appendix F: chained bilateral and rolling 6-semester window indices",
  "Online Appendix F: mean and median price-per-litre indices (no quality control)",
  "Online Appendix F: quarterly volatility, autocorrelation and quarter effects",
  "Appendix A: hedonic trends from 2006 and from 2007",
  "Figure 1 data", "Figure 2 data", "Figure 3 data (bands)", "Figure 3 data (quarterly)", "Figure 4 data",
  "Figure 5 data: from the long-run trend to the net real return (value-weighted Cognac 100, % a year)",
  "Figure 6 data: long-only efficient frontiers (mean excess return and volatility, % a year)",
  "Section 5.4 and Online Appendix F5: tests of the gaps between price strata and between weightings (transactions, blocks, two levels)",
  "Section 5.6: basket ranked on 2006-2018 sales, estimated on 2019S1-2026S1 sales, vs baseline",
  "Section 5.2: naive price indices and unweighted Cognac 100 net of fees and in real terms (trend since 2015, % a year)",
  "Table 8: implied emotional yield, shortfall relative to equities and bonds with the same Dimson betas, gross and net of fees",
  "Section 5.5: block bootstrap of the portfolio statistics (long-only tangency weight, Sharpe gain, minimum-variance volatility)",
  "Table 7: benchmark return concept, total-return vs price indices, 2015S1-2026S1",
  "Table 7: Sharpe difference of the Cognac 100 with the MSCI World, net-return and price index"))
wb <- createWorkbook(); addWorksheet(wb, "README"); writeData(wb, "README", README); setColWidths(wb, "README", 1:2, c(26, 150))
for (n in names(EX)) { sh <- substr(n, 1, 31); addWorksheet(wb, sh); writeData(wb, sh, EX[[n]]) }
saveWorkbook(wb, "out/cognac100_supplementary.xlsx", overwrite = TRUE)
writeLines(capture.output(sessionInfo()), "out/sessionInfo_cognac100_full.txt")
cat("Exhibits written to out/ in", round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), "s\n")

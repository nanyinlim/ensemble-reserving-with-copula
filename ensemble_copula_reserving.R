#==================================================================
# 0. Import Data
# Thesis: 4.1 (Persiapan Data)
#==================================================================
library(readxl)
library(ggplot2)
library(ADLP)
library(copula)

data <- "data/data_5006231101.xlsx"
raw.1 <- read_excel(data , sheet = "pro")
raw.2 <- read_excel(data , sheet = "cre")
raw.3 <- read_excel(data , sheet = "lia")

#==================================================================
# 1. Prepare Three LOB Data
# Thesis: Sections 4.1 (Persiapan Data)
#==================================================================
prepare <- function(raw) {
  names(raw)[1] <- "TY"
  Y   <- as.matrix(raw[-1])                                         # Cumulative paid triangle
  i   <- which(!is.na(Y), arr.ind = TRUE)                           # Observed cells
  dat <- data.frame(TY = raw$TY[i[, 1]], DY = i[, 2], Y = Y[i])
  
  dat$CY  <- dat$TY + dat$DY - 1                                    # Calendar year
  dat     <- dat[dat$CY <= 2024, ]                                  # Historical data only
  dat     <- dat[order(dat$TY, dat$DY), ]                           # Sort by TY and DY
  dat$X   <- ave(dat$Y, dat$TY, FUN = function(y) c(y[1], diff(y))) # Cumulative to incremental
  dat$Y   <- NULL
  dat$CYc <- dat$CY - 2014                                          # Calendar year relative to 2014
  rownames(dat) <- NULL
  dat}

dat.1 <- prepare(raw.1) # Property
dat.2 <- prepare(raw.2) # Credit
dat.3 <- prepare(raw.3) # Liability
rm(prepare)

#==================================================================
# 2. Exploratory Data Analysis (CY <= 2024)
# Thesis: Section 4.2 (Analisis Karakteristik Data)
#==================================================================
eda.dat <- rbind(transform(dat.1, LOB = "Property"), transform(dat.2, LOB = "Credit"), transform(dat.3, LOB = "Liability"))
eda.dat$LOB <- factor(eda.dat$LOB, levels = c("Property", "Credit", "Liability"))

# Table 4.4: Descriptive Statistics
eda.summary <- aggregate(X ~ LOB, eda.dat, function(x)
  c(Min = min(x), Q1 = unname(quantile(x, 0.25)), Median = median(x),
    Mean = mean(x), Q3 = unname(quantile(x, 0.75)), Max = max(x),
    SD = sd(x), N = length(x), Total = sum(x)))

eda.summary <- data.frame(LOB = eda.summary$LOB, round(eda.summary$X, 3))
print(eda.summary, row.names = FALSE)

# Figure 4.1: Historical Incremental Paid Triangle Heatmap
p.heatmap <- ggplot(eda.dat, aes(x = DY, y = TY)) +
  geom_tile(data = expand.grid(TY = 2014:2024, DY = 1:11, LOB = levels(eda.dat$LOB)),
            fill = "#EDF0F3", color = "white", width = 0.97, height = 0.97) +
  geom_tile(aes(fill = X), color = "white", width = 0.97, height = 0.97) +
  facet_wrap(~LOB, nrow = 1) + scale_x_continuous(breaks = 1:11, expand = expansion(add = 0.5)) +
  scale_y_reverse(breaks = 2014:2024, expand = expansion(add = 0.5)) +
  scale_fill_gradientn(
    colors = c("#DCEFEA", "#9EC9C0", "#4C9A8A", "#527FA4", "#354E75"),
    trans = "log10", limits = c(1, 3000),
    breaks = c(1, 10, 100, 1000), labels = c("1", "10", "100", "1.000"),
    name = "Paid loss\n(€m, log scale)",
    guide = guide_colorbar(direction = "vertical", title.position = "top",
                           barheight = grid::unit(5, "cm"), barwidth = grid::unit(0.35, "cm"))) +
  coord_fixed() +
  labs(x = "Development Year", y = "Treaty Year") +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank(), legend.position = "right",
        strip.text = element_text(face = "bold", size = 12, color = "#344054"),
        axis.title = element_text(face = "bold", color = "#344054"),
        axis.text = element_text(color = "#596579", size = 9.5),
        legend.title = element_text(size = 9, color = "#344054"),
        legend.text = element_text(size = 9, color = "#596579"),
        panel.spacing = grid::unit(0.5, "lines"),
        plot.margin = margin(5, 6, 5, 6))
print(p.heatmap)

# Figure 4.2: Average Payment Shares (TY2014–2019, DY1–6)
eda.share <- subset(eda.dat, TY %in% 2014:2019 & DY <= 6)
eda.share$Share <- 100 * eda.share$X /
  ave(eda.share$X, eda.share$LOB, eda.share$TY, FUN = sum)
eda.share <- aggregate(Share ~ LOB + DY, eda.share, mean)

p.share <- ggplot(eda.share, aes(x = DY, y = Share, color = LOB)) +
  geom_line(linewidth = 1.1, lineend = "round") +
  geom_point(aes(shape = LOB), size = 2.8) +
  geom_text(
    data = subset(eda.share, DY == 2 & LOB != "Liability"),
    aes(y = Share + ifelse(LOB == "Property", 2, -2.3),
        label = paste0(formatC(Share, format = "f", digits = 1, decimal.mark = ","), "%")),
    size = 3.7, fontface = "bold", show.legend = FALSE) +
  geom_text(
    data = subset(eda.share, DY == 5 & LOB == "Liability"),
    aes(y = Share + 1.8,
        label = paste0(formatC(Share, format = "f", digits = 1, decimal.mark = ","), "%")),
    size = 3.7, fontface = "bold", show.legend = FALSE) +
  geom_text(
    data = subset(eda.share, DY == 6),
    aes(x = 6.15,
        label = paste0(LOB, "  ", formatC(Share, format = "f",
                                          digits = 1, decimal.mark = ","), "%")),
    hjust = 0, size = 3.7, fontface = "bold", show.legend = FALSE) +
  scale_x_continuous(breaks = 1:6, limits = c(0.9, 7.2)) +
  scale_y_continuous(breaks = seq(0, 40, 10), labels = function(x) paste0(x, "%")) +
  scale_color_manual(values = c("Property" = "#C76D5E", "Credit" = "#4C9A8A",
                                "Liability" = "#5A78A6")) +
  scale_shape_manual(values = c("Property" = 16, "Credit" = 17, "Liability" = 15)) +
  coord_cartesian(ylim = c(0, 46), clip = "off") +
  labs(x = "Development Year", y = "Average share of DY1–DY6 payments") +
  theme_classic(base_size = 12) +
  theme(legend.position = "none",
        axis.title = element_text(face = "bold", color = "#344054"),
        axis.text = element_text(color = "#596579"),
        axis.line = element_line(color = "#8D98A4", linewidth = 0.3),
        axis.ticks = element_line(color = "#8D98A4", linewidth = 0.3),
        panel.grid.major.y = element_line(color = "#E4E8ED", linewidth = 0.35),
        plot.margin = margin(6, 8, 6, 6))
print(p.share)

#==================================================================
# 3. Rolling Validation (CY2020–CY2024)
# Thesis: Sections 4.3 and 4.5 (Distribusi Prediktif dan Validasi)
#==================================================================
rolling_validation <- function(dat) {
  cells <- list()
  densities <- list()
  
  for (v in 2020:2024) {
    train <- dat[dat$CY < v, ]
    valid <- dat[dat$CY == v & dat$DY %in% 2:(v - 2014), ]
    valid <- valid[order(valid$DY), ]
    
    # Three Lognormal component models
    m1 <- lm(log(X) ~ factor(TY) + factor(DY), data = train)
    m2 <- lm(log(X) ~ factor(TY) + log(DY) + DY, data = train)
    m3 <- lm(log(X) ~ factor(DY) + CYc, data = train)
    
    sigma <- c(sqrt(mean(residuals(m1)^2)), sqrt(mean(residuals(m2)^2)), sqrt(mean(residuals(m3)^2)))
    
    # Out-of-sample predictive densities
    densities[[as.character(v)]] <- cbind(
      Model1 = dlnorm(valid$X, predict(m1, valid), sigma[1]),
      Model2 = dlnorm(valid$X, predict(m2, valid), sigma[2]),
      Model3 = dlnorm(valid$X, predict(m3, valid), sigma[3]))
    cells[[as.character(v)]] <- valid[c("TY", "DY", "CY", "X")]}
  
  cell <- do.call(rbind, cells)
  density <- do.call(rbind, densities)
  rownames(cell) <- rownames(density) <- NULL
  list(cell = cell, density = density, nls = -log(density))}

val.1 <- rolling_validation(dat.1) # Property
val.2 <- rolling_validation(dat.2) # Credit
val.3 <- rolling_validation(dat.3) # Liability
rm(rolling_validation)

# Rolling Validation Summary (Table 4.5)
print(data.frame(CY = 2020:2024, Training = sapply(2020:2024, function(v) sum(dat.1$CY < v)),
                 Validation = as.integer(table(val.1$cell$CY))), row.names = FALSE)

# Mean Validation NLS by Component Model (Table 4.11)
print(round(rbind(Property = colMeans(val.1$nls), Credit = colMeans(val.2$nls), Liability = colMeans(val.3$nls)), 4))

#==================================================================
# 4. Marginal Strategies (BMV, EW, SLP, ADLP)
# Thesis: Section 4.6 (Strategi Marginal)
#==================================================================
ew_weights <- setNames(rep(1/3, 3), colnames(val.1$density))

m.strat <- function(val) {
  d <- val$density
  
  # Best Model in Validation (BMV)
  mean.nls <- colMeans(val$nls)
  best.model <- names(which.min(mean.nls))
  w.bmv <- setNames(as.numeric(colnames(d) == best.model), colnames(d))
  
  # Equal Weights (EW)
  ew.score <- mean(-log(as.numeric(d %*% ew_weights)))
  
  # Standard Linear Pool (SLP)
  w.slp <- MM_optim(ew_weights, d, niter = 10000)$finalparams
  w.slp <- setNames(w.slp / sum(w.slp), colnames(d))
  d.slp <- as.numeric(d %*% w.slp)
  
  # Accident and Development Period Adjusted Linear Pool (ADLP)
  splits <- head(sort(unique(val$cell$TY)), -1)
  adlp_table <- data.frame(split_TY = splits, NLS = numeric(length(splits)))
  w1_list <- vector("list", length(splits))
  
  for (k in seq_along(splits)) {
    mature <- val$cell$TY <= splits[k]
    w1 <- MM_optim(ew_weights, d[mature, , drop = FALSE], niter = 10000)$finalparams
    w1 <- setNames(w1 / sum(w1), colnames(d))
    
    d.adlp <- d.slp
    d.adlp[mature] <- as.numeric(d[mature, , drop = FALSE] %*% w1)
    adlp_table$NLS[k] <- mean(-log(d.adlp))
    w1_list[[k]] <- w1}
  
  best <- which.min(adlp_table$NLS)
  list(
    bmv = list(model = best.model, weights = w.bmv, component_nls = mean.nls,
               score = mean(-log(as.numeric(d %*% w.bmv)))),
    ew = list(weights = ew_weights, score = ew.score),
    slp = list(weights = w.slp, score = mean(-log(d.slp))),
    adlp = list(table = adlp_table, split = splits[best],
                w1 = w1_list[[best]], w2 = w.slp, score = adlp_table$NLS[best]))}

m1 <- m.strat(val.1) # Property
m2 <- m.strat(val.2) # Credit
m3 <- m.strat(val.3) # Liability
rm(m.strat)

# Table 4.20: Marginal Strategy NLS Comparison
print(round(rbind(
  Property = c(BMV = m1$bmv$score, EW = m1$ew$score, SLP = m1$slp$score, ADLP = m1$adlp$score),
  Credit = c(BMV = m2$bmv$score, EW = m2$ew$score, SLP = m2$slp$score, ADLP = m2$adlp$score),
  Liability = c(BMV = m3$bmv$score, EW = m3$ew$score, SLP = m3$slp$score, ADLP = m3$adlp$score)), 4))

# Section 4.6.1: Selected BMV Models (Table 4.11)
print(c(Property = m1$bmv$model, Credit = m2$bmv$model, Liability = m3$bmv$model))

# Table 4.17: Selected ADLP Treaty-Year Splits
print(c(Property = m1$adlp$split, Credit = m2$adlp$split, Liability = m3$adlp$split))

# Table 4.14: SLP Weights
print(round(rbind(Property = m1$slp$weights, Credit = m2$slp$weights, Liability = m3$slp$weights), 4))

# Table 4.18: ADLP Mature-Group Weights
print(round(rbind(Property = m1$adlp$w1, Credit = m2$adlp$w1, Liability = m3$adlp$w1), 4))

#==================================================================
# 5. Final Refit on All Data Until CY2024
# Thesis: Section 4.7 (Estimasi Ulang Model Komponen)
#==================================================================
refit <- function(dat) {
  model1 <- lm(log(X) ~ factor(TY) + factor(DY), data = dat)
  model2 <- lm(log(X) ~ factor(TY) + log(DY) + DY, data = dat)
  model3 <- lm(log(X) ~ factor(DY) + CYc, data = dat)
  
  list(model1 = model1, model2 = model2, model3 = model3,
       sigma.1 = sqrt(mean(residuals(model1)^2)),
       sigma.2 = sqrt(mean(residuals(model2)^2)),
       sigma.3 = sqrt(mean(residuals(model3)^2)))}

fitted1 <- refit(dat.1) # Property
fitted2 <- refit(dat.2) # Credit
fitted3 <- refit(dat.3) # Liability
rm(refit)

# Table 4.22: Refit Lognormal Sigma (MLE)
print(round(rbind(Property = unlist(fitted1[4:6]), Credit = unlist(fitted2[4:6]), Liability = unlist(fitted3[4:6])), 6))

# Credit Refit Estimation Summary
print(round(sapply(fitted2[1:3], function(m)
  c(N = nobs(m), p = m$rank, RSS = deviance(m), Sigma_ML = sqrt(deviance(m) / nobs(m)))), 6))

#==================================================================
# 6. Historical Marginal CDFs & Pseudo-Observations
# Thesis: Section 4.8.1 (Pembentukan PIT dan Pseudo-Observations)
#==================================================================
hist_cdf <- function(dat, fit, m) {
  component_cdf <- cbind(
    Model1 = plnorm(dat$X, predict(fit$model1, dat), fit$sigma.1),
    Model2 = plnorm(dat$X, predict(fit$model2, dat), fit$sigma.2),
    Model3 = plnorm(dat$X, predict(fit$model3, dat), fit$sigma.3))
  
  mature <- dat$TY <= m$adlp$split
  slp_cdf <- as.numeric(component_cdf %*% m$slp$weights)
  adlp_cdf <- as.numeric(component_cdf %*% m$adlp$w2)
  adlp_cdf[mature] <- as.numeric(component_cdf[mature, , drop = FALSE] %*% m$adlp$w1)
  
  data.frame(TY = dat$TY, DY = dat$DY, CY = dat$CY, Mature = mature, SLP_CDF = slp_cdf, ADLP_CDF = adlp_cdf)}

cdf.1 <- hist_cdf(dat.1, fitted1, m1) # Property
cdf.2 <- hist_cdf(dat.2, fitted2, m2) # Credit
cdf.3 <- hist_cdf(dat.3, fitted3, m3) # Liability
rm(hist_cdf)

# Rank-Based Pseudo-Observations
u.slp  <- pobs(cbind(Property = cdf.1$SLP_CDF, Credit = cdf.2$SLP_CDF, Liability = cdf.3$SLP_CDF))
u.adlp <- pobs(cbind(Property = cdf.1$ADLP_CDF, Credit = cdf.2$ADLP_CDF, Liability = cdf.3$ADLP_CDF))

# Difference Between SLP and ADLP Historical PITs
print(c(Property = sum(abs(cdf.1$SLP_CDF - cdf.1$ADLP_CDF) > 1e-12),
        Credit = sum(abs(cdf.2$SLP_CDF - cdf.2$ADLP_CDF) > 1e-12),
        Liability = sum(abs(cdf.3$SLP_CDF - cdf.3$ADLP_CDF) > 1e-12)))

#==================================================================
# 7. Historical Dependence Analysis & Independence Test
# Thesis: Section 4.8.2 (Korelasi dan Uji Independensi)
#==================================================================
# Table 4.27: Rank-Based Dependence Measures
dep.cor <- rbind(
  SLP_Kendall   = cor(u.slp, method = "kendall")[cbind(c(1, 1, 2), c(2, 3, 3))],
  ADLP_Kendall  = cor(u.adlp, method = "kendall")[cbind(c(1, 1, 2), c(2, 3, 3))],
  SLP_Spearman  = cor(u.slp, method = "spearman")[cbind(c(1, 1, 2), c(2, 3, 3))],
  ADLP_Spearman = cor(u.adlp, method = "spearman")[cbind(c(1, 1, 2), c(2, 3, 3))])
colnames(dep.cor) <- c("Property-Credit", "Property-Liability", "Credit-Liability")
round(dep.cor, 4)

# Figure 4.5: Scatterplot Matrix of Historical Pseudo-Observations
pairs(u.slp, pch = 16, cex = 1.2, col = "#6B83A5", main = "SLP Pseudo-Observations")
pairs(u.adlp, pch = 16, cex = 1.2, col = "#B77B8C", main = "ADLP Pseudo-Observations")

# Multivariate Independence Test
set.seed(101)
indep_sim <- indepTestSim(n = nrow(u.slp), p = ncol(u.slp), N = 100000, verbose = FALSE)
indep.slp  <- indepTest(u.slp, indep_sim)
indep.adlp <- indepTest(u.adlp, indep_sim)
rm(indep_sim)

# Table 4.28: Multivariate Independence Test Results
indep.results <- rbind(
  SLP = c(CvM = indep.slp$global.statistic, Global_p = indep.slp$global.statistic.pvalue,
          Fisher_p = indep.slp$fisher.pvalue, Tippett_p = indep.slp$tippett.pvalue),
  ADLP = c(CvM = indep.adlp$global.statistic, Global_p = indep.adlp$global.statistic.pvalue,
           Fisher_p = indep.adlp$fisher.pvalue, Tippett_p = indep.adlp$tippett.pvalue))
round(indep.results, 6)

#==================================================================
# 8. Specify Candidate Copula Models
# Thesis: Section 4.9 (Pemodelan Copula)
#==================================================================
copula.i <- indepCopula(dim = 3)
copula.g <- normalCopula(dim = 3, dispstr = "un")
copula.t <- tCopula(dim = 3, dispstr = "un", df = 4, df.fixed = FALSE)

#==================================================================
# 9. Fit Candidate Copula Models
# Thesis: Section 4.9.1–4.9.2 (Estimasi Parameter Copula)
#==================================================================
# Gaussian and Student-t copulas (Maximum Pseudo-Likelihood)
fit.g.slp  <- fitCopula(copula.g, u.slp, method = "mpl", estimate.variance = FALSE)
fit.t.slp  <- fitCopula(copula.t, u.slp, method = "mpl", estimate.variance = FALSE, 
                        optim.control = list(maxit = 20000))

fit.g.adlp <- fitCopula(copula.g, u.adlp, method = "mpl", estimate.variance = FALSE)
fit.t.adlp <- fitCopula(copula.t, u.adlp, method = "mpl", estimate.variance = FALSE,
                        optim.control = list(maxit = 20000))

# Table 4.29: Gaussian Copula Parameter Estimates
copula.par.g <- rbind(
  SLP = c(unname(coef(fit.g.slp)), LogLik = as.numeric(logLik(fit.g.slp)), Convergence = fit.g.slp@fitting.stats$convergence),
  ADLP = c(unname(coef(fit.g.adlp)), LogLik = as.numeric(logLik(fit.g.adlp)), Convergence = fit.g.adlp@fitting.stats$convergence))
colnames(copula.par.g) <- c("rho_PC", "rho_PL", "rho_CL", "LogLik", "Convergence")
round(copula.par.g, 4)

# Table 4.30: Student-t Copula Parameter Estimates
copula.par.t <- rbind(
  SLP = c(unname(coef(fit.t.slp)), LogLik = as.numeric(logLik(fit.t.slp)), Convergence = fit.t.slp@fitting.stats$convergence),
  ADLP = c(unname(coef(fit.t.adlp)), LogLik = as.numeric(logLik(fit.t.adlp)), Convergence = fit.t.adlp@fitting.stats$convergence))
colnames(copula.par.t) <- c("rho_PC", "rho_PL", "rho_CL", "df", "LogLik", "Convergence")
round(copula.par.t, 4)

# Figure 4.6: Copula Density Comparison (ADLP, Property–Liability)
uv <- expand.grid(Property = seq(0.05, 0.95, length.out = 151), Liability = seq(0.05, 0.95, length.out = 151))

copula.vis <- rbind(
  transform(uv, Copula = "Independence", Density = 1),
  transform(uv, Copula = "Gaussian", Density = dCopula(as.matrix(uv), normalCopula(param = unname(coef(fit.g.adlp)[2]), dim = 2))),
  transform(uv, Copula = "Student-t", Density = dCopula(as.matrix(uv), tCopula(param = unname(coef(fit.t.adlp)[2]), dim = 2, df = unname(coef(fit.t.adlp)["df"]), df.fixed = TRUE))))
copula.vis$Copula <- factor(copula.vis$Copula, levels = c("Independence", "Gaussian", "Student-t"))

plot.copula <- ggplot(copula.vis, aes(x = Property, y = Liability, fill = Density)) +
  geom_raster(interpolate = TRUE) +
  geom_contour(data = subset(copula.vis, Copula != "Independence"), aes(x = Property, y = Liability, z = Density),
               inherit.aes = FALSE, color = "white", linewidth = 0.3, bins = 7) +
  facet_wrap(~Copula, nrow = 1) + scale_fill_viridis_c(option = "C", name = "Density") +
  coord_equal(expand = FALSE) + labs(x = "Property (u)", y = "Liability (u)") +
  theme_minimal(base_size = 12) +
  theme(panel.grid = element_blank(), strip.text = element_text(face = "bold"),
        plot.background = element_rect(fill = "white", color = NA))
plot.copula

#==================================================================
# 10. Copula Goodness-of-Fit Tests
# Thesis: Section 4.9.3 (Goodness-of-Fit Copula)
#==================================================================
set.seed(101)
# Gaussian Copula GOF
gof.g.slp <- gofCopula(copula.g, u.slp, N = 1000, method = "SnB", estim.method = "mpl", simulation = "pb", verbose = FALSE,
                       optim.control = list(maxit = 20000))
gof.g.adlp <- gofCopula(copula.g, u.adlp, N = 1000, method = "SnB", estim.method = "mpl", simulation = "pb", verbose = FALSE,
                        optim.control = list(maxit = 20000))

# Student-t Copula GOF (Conditional on Estimated Fixed df)
t.gof.slp <- tCopula(dim = 3, dispstr = "un", df = unname(coef(fit.t.slp)["df"]), df.fixed = TRUE)
t.gof.adlp <- tCopula(dim = 3, dispstr = "un", df = unname(coef(fit.t.adlp)["df"]), df.fixed = TRUE)

gof.t.slp <- gofCopula(t.gof.slp, u.slp, N = 1000, method = "SnB", estim.method = "mpl", simulation = "pb", verbose = FALSE,
                       optim.control = list(maxit = 20000))
gof.t.adlp <- gofCopula(t.gof.adlp, u.adlp, N = 1000, method = "SnB", estim.method = "mpl", simulation = "pb", verbose = FALSE,
                        optim.control = list(maxit = 20000))
rm(t.gof.slp, t.gof.adlp)

# Table 4.31: Copula Goodness-of-Fit Results
gof.results <- data.frame(
  Strategy  = rep(c("SLP", "ADLP"), each = 2),
  Copula    = rep(c("Gaussian", "Student-t"), 2),
  Statistic = c(unname(gof.g.slp$statistic), unname(gof.t.slp$statistic), unname(gof.g.adlp$statistic), unname(gof.t.adlp$statistic)),
  P_value   = c(gof.g.slp$p.value, gof.t.slp$p.value, gof.g.adlp$p.value, gof.t.adlp$p.value))
cbind(gof.results[1:2], round(gof.results[-(1:2)], 4))

#==================================================================
# 11. Tail Dependence Analysis
# Thesis: Section 4.9.4 (Tail Dependence)
#==================================================================
# Table 4.32: Tail Dependence Coefficients
rho.slp  <- coef(fit.t.slp)[1:3]
rho.adlp <- coef(fit.t.adlp)[1:3]
df.slp   <- unname(coef(fit.t.slp)["df"])
df.adlp  <- unname(coef(fit.t.adlp)["df"])

tail.results <- data.frame(
  Strategy = rep(c("SLP", "ADLP"), each = 3),
  Pair = rep(c("Property-Credit", "Property-Liability", "Credit-Liability"), 2),
  Independence = 0,
  Gaussian = 0,
  Student_t = c(
    2 * pt(-sqrt((df.slp + 1) * (1 - rho.slp) / (1 + rho.slp)), df = df.slp + 1),
    2 * pt(-sqrt((df.adlp + 1) * (1 - rho.adlp) / (1 + rho.adlp)), df = df.adlp + 1) ))
cbind(tail.results[1:4],Student_t = formatC(tail.results$Student_t, format = "e", digits = 4))

# Conditional Tail Probability Data (ADLP, Property-Liability)
q <- sort(unique(c(seq(0.80, 0.99, length.out = 100), 0.95, 0.99)))
cop.g <- normalCopula(param = unname(coef(fit.g.adlp)[2]), dim = 2)

# Student-t Conditional Exceedance Probability (Non-integer df)
p.t <- vapply(q, function(p) {
  z <- qt(p, df = df.adlp)
  rho <- unname(rho.adlp[2])
  
  integrate(function(x) {
    scale <- sqrt((df.adlp + x^2) * (1 - rho^2) / (df.adlp + 1))
    dt(x, df = df.adlp) *
      pt((rho * x - z) / scale, df = df.adlp + 1)
  }, lower = z, upper = Inf, rel.tol = 1e-8)$value / (1 - p)
}, numeric(1))

tail.data <- rbind(
  data.frame(q = q, Copula = "Independence", Probability = 1 - q),
  data.frame(q = q, Copula = "Gaussian",
             Probability = (1 - 2 * q + pCopula(cbind(q, q), cop.g)) / (1 - q)),
  data.frame(q = q, Copula = "Student-t", Probability = p.t))

tail.data$Copula <- factor(tail.data$Copula, levels = c("Independence", "Gaussian", "Student-t"))

# Figure 4.7: Conditional Tail Probability (ADLP, Property–Liability)
plot.tail <- ggplot(tail.data, aes(x = q, y = Probability, color = Copula, linetype = Copula)) +
  geom_vline(xintercept = c(0.95, 0.99), color = "#DCE2E8", linetype = "dotted", linewidth = 0.4) +
  geom_line(linewidth = 1.1, lineend = "round") +
  geom_point(data = subset(tail.data, q %in% c(0.95, 0.99)),shape = 21, fill = "white", size = 2.3, stroke = 0.9
  ) +
  scale_color_manual(values = c("Independence" = "#7A8594","Gaussian" = "#2563A6","Student-t" = "#D97732"
  )) +
  scale_linetype_manual(values = c("Independence" = "dotted","Gaussian" = "solid","Student-t" = "longdash"
  )) +
  scale_x_continuous(breaks = c(0.80, 0.85, 0.90, 0.95, 0.99),labels = c("80%", "85%", "90%", "95%", "99%")
  ) +
  scale_y_continuous(breaks = seq(0, 0.20, 0.05),labels = c("0%", "5%", "10%", "15%", "20%")
  ) +
  coord_cartesian(xlim = c(0.80, 0.995), ylim = c(0, 0.205)) +
  labs(x = "Quantile Threshold (q)",y = "Conditional Probability",color = NULL,linetype = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "#EDF0F3", linewidth = 0.35),
    axis.title = element_text(size = 11, color = "#374151"),axis.text = element_text(size = 10, color = "#6B7280"),
    legend.position = "bottom", legend.text = element_text(size = 10.5, color = "#374151"),
    legend.key.width = grid::unit(20, "pt"), plot.margin = margin(12, 18, 10, 12))
plot.tail

#==================================================================
# 12. Prepare CY2025 Test Data
# Thesis: Section 4.10 (Marginal Forecast CY2025)
#==================================================================
test <- data.frame(DY = 2:11)
test$TY <- 2025 - test$DY + 1
test$CY <- 2025
test$CYc <- test$CY - 2014
test <- test[c("TY", "DY", "CY", "CYc")]

# Final Test Positions (CY2025)
print(test, row.names = FALSE)

#==================================================================
# 13. Marginal Predictive Distributions
# Thesis: Section 4.10.1 (Marginal Predictive Distribution)
#==================================================================
# 13a. Component Parameters and Strategy Weights
strategies <- c("BMV", "EW", "SLP", "ADLP")
make_pred <- function(fit, m) {
  eta <- cbind(Model1 = predict(fit$model1, newdata = test),
               Model2 = predict(fit$model2, newdata = test),
               Model3 = predict(fit$model3, newdata = test))
  sigma <- c(fit$sigma.1, fit$sigma.2, fit$sigma.3)
  
  w <- lapply(list(BMV = m$bmv$weights, EW = m$ew$weights,
                   SLP = m$slp$weights, ADLP = m$adlp$w2),
              function(x) matrix(rep(x, nrow(test)), nrow = nrow(test), byrow = TRUE))
  
  mature <- test$TY <= m$adlp$split
  w$ADLP[mature, ] <- matrix(rep(m$adlp$w1, sum(mature)), nrow = sum(mature), byrow = TRUE)
  
  # Component and Pooled Predictive Means
  mu <- exp(sweep(eta, 2, sigma^2 / 2, "+"))
  mean <- sapply(strategies, function(s) rowSums(mu * w[[s]]))
  list(eta = eta, sigma = sigma, w = w, mean = mean)}

pred.1 <- make_pred(fitted1, m1) # Property
pred.2 <- make_pred(fitted2, m2) # Credit
pred.3 <- make_pred(fitted3, m3) # Liability
rm(make_pred)
pred <- list(pred.1, pred.2, pred.3)

# 13b. Marginal Predictive Means
mean.2025 <- array(NA_real_, dim = c(nrow(test), 3, 4),dimnames = list(NULL, c("Property", "Credit", "Liability"), strategies))
mean.2025[, 1, ] <- pred.1$mean
mean.2025[, 2, ] <- pred.2$mean
mean.2025[, 3, ] <- pred.3$mean

# Table 4.33: Credit Predictive Means by Development Year
round(cbind(test[c("TY", "DY")], mean.2025[, "Credit", ]), 2)

# Table 4.34: Total Predictive Means by LOB and Strategy
round(rbind(Property = colSums(pred.1$mean),
            Credit = colSums(pred.2$mean),
            Liability = colSums(pred.3$mean)), 2)

# 13c. Marginal Predictive CDF
marginal_cdf <- function(x, pred, s) {
  F <- cbind(Model1 = plnorm(x, pred$eta[, 1], pred$sigma[1]),
             Model2 = plnorm(x, pred$eta[, 2], pred$sigma[2]),
             Model3 = plnorm(x, pred$eta[, 3], pred$sigma[3]))
  rowSums(F * pred$w[[s]])}

# 13d. Marginal Predictive Density
marginal_density <- function(x, pred, s) {
  d <- cbind(Model1 = dlnorm(x, pred$eta[, 1], pred$sigma[1]),
             Model2 = dlnorm(x, pred$eta[, 2], pred$sigma[2]),
             Model3 = dlnorm(x, pred$eta[, 3], pred$sigma[3]))
  rowSums(d * pred$w[[s]])}

#==================================================================
# 14. CY2025 Final Marginal Evaluation
# Thesis: Section 4.10.2 (Evaluasi Kinerja Strategi Marginal)
#==================================================================
# 14a. Actual CY2025 Incremental Payments
get_actual <- function(raw, test) {
  Y <- as.matrix(raw[-1])
  rows <- match(test$TY, raw[[1]])
  X <- Y[cbind(rows, test$DY)] - Y[cbind(rows, test$DY - 1)]
  data.frame(test, X = X)}

test.1 <- get_actual(raw.1, test) # Property
test.2 <- get_actual(raw.2, test) # Credit
test.3 <- get_actual(raw.3, test) # Liability

actual.2025 <- cbind(Property = test.1$X, Credit = test.2$X, Liability = test.3$X)
rm(get_actual)

# Actual CY2025 Incremental Payments
round(cbind(test[c("TY", "DY")], actual.2025), 3)

# 14b. Evaluate Marginal Predictive Distributions
evaluate_marginal <- function(l) {
  actual <- actual.2025[, l]
  p <- pred[[l]]
  
  # Predictive Densities and Negative Logarithmic Score
  density <- sapply(strategies, function(s) marginal_density(actual, p, s))
  nls <- -log(density)
  
  # CRPS: Numerical Integration of the Marginal Mixture CDF
  crps <- sapply(strategies, function(s)
    vapply(seq_along(actual), function(r) {
      F <- function(x) Reduce(`+`, lapply(1:3, function(m)
        p$w[[s]][r, m] * plnorm(x, p$eta[r, m], p$sigma[m])))
      integrate(function(x) F(x)^2, 0, actual[r], rel.tol = 1e-8)$value +
        integrate(function(x) (1 - F(x))^2, actual[r], Inf, rel.tol = 1e-8)$value
    }, numeric(1)))
  
  # Point Prediction Errors
  error <- sweep(mean.2025[, l, ], 1, actual, "-")
  
  # Evaluation Summary
  metrics <- data.frame(
    Strategy = strategies,
    NLS = colMeans(nls),
    CRPS = colMeans(crps),
    WAPE = 100 * colSums(abs(error)) / sum(actual),
    Relative_Bias = 100 * colSums(error) / sum(actual))
  list(density = density, nls = nls, crps = crps, error = error, metrics = metrics)}

# 14c. Evaluate Three Lines of Business
eval.1 <- evaluate_marginal(1) # Property
eval.2 <- evaluate_marginal(2) # Credit
eval.3 <- evaluate_marginal(3) # Liability
rm(evaluate_marginal)

# Table 4.35: Final Marginal Evaluation Results
marginal_results <- rbind(
  data.frame(LOB = "Property", eval.1$metrics),
  data.frame(LOB = "Credit", eval.2$metrics),
  data.frame(LOB = "Liability", eval.3$metrics))
rownames(marginal_results) <- NULL
cbind(marginal_results[1:2], round(marginal_results[-(1:2)], 4))

# 14d. Actual vs Predictive Mean Visualization
plot_marginal <- function(l) {
  actual <- data.frame(DY = test$DY, Value = actual.2025[, l])
  predicted <- data.frame(
    DY = rep(test$DY, times = length(strategies)),
    Strategy = factor(rep(strategies, each = nrow(test)), levels = strategies),
    Value = as.vector(mean.2025[, l, ]))
  
  # Horizontal Offsets for Predictive Means
  predicted$X <- predicted$DY + rep(c(-0.21, -0.07, 0.07, 0.21), each = nrow(test))
  ggplot() +
    geom_point(data = predicted, aes(x = X, y = Value, color = Strategy, shape = Strategy),  size = 2.7) +
    geom_segment(data = actual, aes(x = DY - 0.27, xend = DY + 0.27, y = Value, yend = Value), color = "#303640", linewidth = 0.7) +
    geom_point(data = actual, aes(x = DY, y = Value), shape = 21, fill = "white", color = "#303640", size = 2.6, stroke = 0.8) +
    scale_color_manual(values = c(BMV = "#947EB6", EW = "#2DA29A", SLP = "#347CB4", ADLP = "#D98B3D")) +
    scale_shape_manual(values = c(BMV = 16, EW = 15, SLP = 18, ADLP = 17)) +
    scale_x_continuous(breaks = test$DY, labels = paste0("DY", test$DY, "\nTY", test$TY)) +
    scale_y_continuous(labels = scales::label_number(big.mark = ".", decimal.mark = ","), expand = expansion(mult = c(0.03, 0.07))) +
    labs(x = "Development Year / Treaty Year", y = "Pembayaran incremental (juta euro)", color = NULL, shape = NULL) +
    theme_minimal(base_size = 11) +
    theme(
      panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(color = "#E2E7EC", linewidth = 0.35),
      axis.title = element_text(face = "bold", size = 11, color = "#303640"),
      axis.text = element_text(size = 9, color = "#657184"), axis.text.x = element_text(lineheight = 0.95),
      legend.position = "inside", legend.position.inside = c(0.99, 0.98), legend.justification = c(1, 1),
      legend.direction = "vertical", legend.background = element_rect(fill = "white", color = NA),
      legend.text = element_text(size = 10), legend.key.height = grid::unit(13, "pt"), plot.margin = margin(10, 15, 10, 10))}

# Figures 4.8–4.10: Marginal Predictive Means
plot_marginal(1) # Figure 4.8: Property
plot_marginal(2) # Figure 4.9: Credit
plot_marginal(3) # Figure 4.10: Liability

#==================================================================
# 15. Predictive Simulation for Aggregate Distributions
# Thesis: Section 4.11.1 (Simulasi Joint Predictive Distribution)
#==================================================================
# 15a. Inverse CDF of Lognormal Mixture
mix_q_vec <- function(p, eta, sigma, w) {
  p <- pmin(pmax(p, 1e-12), 1 - 1e-12)
  q <- sapply(1:3, function(m) qnorm(p, eta[m], sigma[m]))
  lo <- apply(q, 1, min)
  hi <- apply(q, 1, max)
  
  for (k in 1:40) {
    z <- (lo + hi) / 2
    cdf <- w[1] * pnorm(z, eta[1], sigma[1]) +
      w[2] * pnorm(z, eta[2], sigma[2]) +
      w[3] * pnorm(z, eta[3], sigma[3])
    lo <- ifelse(cdf < p, z, lo)
    hi <- ifelse(cdf >= p, z, hi)}
  exp((lo + hi) / 2)}

# 15b. Simulation Setup
N <- 100000
copulas <- list(SLP = list(Independence = copula.i,Gaussian = fit.g.slp@copula, Student_t = fit.t.slp@copula),
                ADLP = list(Independence = copula.i, Gaussian = fit.g.adlp@copula, Student_t = fit.t.adlp@copula))
models <- paste(rep(c("SLP", "ADLP"), each = 3), rep(c("Independence", "Gaussian", "Student_t"), 2), sep = "_")

sim.joint <- setNames(lapply(models, function(x)
  array(NA_real_, dim = c(N, 3, nrow(test)), 
        dimnames = list(NULL, c("Property", "Credit", "Liability"), paste0("DY", test$DY)))), models)
sim.marg <- list(BMV = array(NA_real_, dim = c(N, 3, nrow(test))),EW = array(NA_real_, dim = c(N, 3, nrow(test))))

# 15c. Marginal and Joint Predictive Simulation
set.seed(101)

for (r in seq_len(nrow(test))) {
  # BMV and EW Marginal Simulations
  for (s in c("BMV", "EW")) {
    for (l in 1:3) {
      sim.marg[[s]][, l, r] <- mix_q_vec(
        runif(N), pred[[l]]$eta[r, ],
        pred[[l]]$sigma, pred[[l]]$w[[s]][r, ])}}
  
  # SLP and ADLP Joint Simulations
  for (s in c("SLP", "ADLP")) {
    u <- lapply(copulas[[s]], function(cp) rCopula(N, cp))
    
    if (r == 10 && s == "ADLP") {
      u.example <- u$Gaussian[1, ]
      z.example <- qnorm(u.example)}
    
    for (h in names(u)) {
      for (l in 1:3) {
        sim.joint[[paste(s, h, sep = "_")]][, l, r] <- mix_q_vec(
          u[[h]][, l], pred[[l]]$eta[r, ],
          pred[[l]]$sigma, pred[[l]]$w[[s]][r, ])}}}}

sim.marg$SLP <- sim.joint$SLP_Independence
sim.marg$ADLP <- sim.joint$ADLP_Independence

# 15d. Simulation Results
# Table 4.36: ADLP-Gaussian Simulated Payments (Selected Replications)
round(cbind(Replication = c(1:3, N - 1, N), apply(sim.joint$ADLP_Gaussian[c(1:3, N - 1, N), , , drop = FALSE], c(1, 2), sum)), 4)

# 15e. Aggregate Simulated Payments by LOB
total.lob <- lapply(sim.joint, function(x) apply(x, c(1, 2), sum))
total.port <- lapply(total.lob, rowSums)

# Table 4.37: Simulated Payment Summary by LOB and Model
sim.summary <- do.call(rbind, lapply(
  c("Property", "Credit", "Liability"), function(lob)
    do.call(rbind, lapply(models, function(m) {
      x <- total.lob[[m]][, lob]
      data.frame(LOB = lob, Model = m,Mean = mean(x),Median = median(x),
                 P5 = unname(quantile(x, 0.05)),P95 = unname(quantile(x, 0.95)))}))))

rownames(sim.summary) <- NULL
cbind(sim.summary[1:2], round(sim.summary[-(1:2)], 4))

# Monte Carlo Mean vs Analytical Mean
sim.check <- t(sapply(names(sim.joint), function(m) {
  total <- rowSums(matrix(sim.joint[[m]], nrow = N))
  expected <- sum(mean.2025[, , sub("_.*", "", m)])
  c(Analytical = expected, Simulated = mean(total), MC_SE = sd(total) / sqrt(N), Difference = mean(total) - expected)}))
round(sim.check, 2)

#==================================================================
# 16. CY2025 Joint Predictive Evaluation
# Thesis: Section 4.11.2 (Evaluasi Kinerja Prediksi Multivariat)
#==================================================================
# 16a. Joint Negative Logarithmic Score
joint_nls <- matrix(NA_real_, nrow = nrow(test), ncol = length(models), dimnames = list(NULL, models))

for (s in c("SLP", "ADLP")) {
  # Marginal CDFs at Actual CY2025 Payments
  u <- sapply(1:3, function(l) marginal_cdf(actual.2025[, l], pred[[l]], s))
  u <- pmin(pmax(u, 1e-10), 1 - 1e-10)
  
  # Sum of Marginal Log-Densities
  logm <- rowSums(sapply(1:3, function(l)
    log(marginal_density(actual.2025[, l], pred[[l]], s))))
  
  # Joint Predictive Densities
  for (h in names(copulas[[s]])) {
    name <- paste(s, h, sep = "_")
    joint_nls[, name] <- -(logm + dCopula(u, copulas[[s]][[h]], log = TRUE))}}

# 16b. Energy Score (Consecutive-Pair Approach)
joint_es <- sapply(models, function(name)
  vapply(seq_len(nrow(test)), function(r) {
    x <- sim.joint[[name]][, , r]
    y <- actual.2025[r, ]
    
    first <- mean(sqrt(rowSums(sweep(x, 2, y, "-")^2)))
    second <- mean(sqrt(rowSums((x[-N, , drop = FALSE] - x[-1, , drop = FALSE])^2)))
    first - 0.5 * second
  }, numeric(1)))

# 16c. Joint Evaluation Summary
# Table 4.38: Final Joint Predictive Evaluation
joint_results <- data.frame(Strategy = rep(c("SLP", "ADLP"), each = 3), Copula = rep(c("Independence", "Gaussian", "Student-t"), 2),
                            JNLS = colMeans(joint_nls),Energy_Score = colMeans(joint_es))
rownames(joint_results) <- NULL
cbind(joint_results[1:2], round(joint_results[-(1:2)], 4))

#==================================================================
# 17. Aggregate Predictive Risk
# Thesis: Section 4.12.1 (Distribusi Pembayaran Agregat dan Pengukuran Risiko)
#==================================================================
# 17a. Aggregate Simulated CY2025 Payments

# Table 4.39: ADLP-Gaussian Aggregate Payments (Selected Replications)
round(cbind(Replication = c(1:3, N - 1, N),total.lob$ADLP_Gaussian[c(1:3, N - 1, N), , drop = FALSE],
            Portfolio = total.port$ADLP_Gaussian[c(1:3, N - 1, N)]), 2)

# 17b. Aggregate Risk Measures
aggregate_risk <- function(x) {
  q <- unname(quantile(x, c(0.95, 0.99)))
  c(Mean = mean(x), SD = sd(x), VaR95 = q[1], TVaR95 = mean(x[x >= q[1]]), VaR99 = q[2], TVaR99 = mean(x[x >= q[2]]))}

aggregate_results <- data.frame(Strategy = rep(c("SLP", "ADLP"), each = 3),
                                Copula = rep(c("Independence", "Gaussian", "Student-t"), 2),
                                t(vapply(total.port, aggregate_risk, numeric(6))))
rownames(aggregate_results) <- NULL

# Table 4.40: Aggregate Portfolio Risk Measures
cbind(aggregate_results[1:2], round(aggregate_results[-(1:2)], 2))

# 17c. Portfolio Predictive Intervals (90%)
interval.90 <- data.frame(
  Model = names(total.port),
  t(vapply(total.port, function(x)
    unname(quantile(x, c(0.05, 0.50, 0.95))), numeric(3))))

colnames(interval.90)[2:4] <- c("Lower90", "Median", "Upper90")
interval.90$Actual <- sum(actual.2025)
interval.90$Inside90 <- with(interval.90, Actual >= Lower90 & Actual <= Upper90)

# Predictive Interval Summary
cbind(interval.90[1], round(interval.90[2:5], 2), Inside90 = interval.90$Inside90)

# 17d. Aggregate Predictive Distribution Visualization
# Figure 4.11: SLP-Independence Aggregate Predictive Distribution
local({
  x <- total.port[["SLP_Independence"]]
  
  actual <- sum(actual.2025)
  mu <- mean(x)
  var95 <- unname(quantile(x, 0.95))
  var99 <- unname(quantile(x, 0.99))
  
  d    <- density(x, n = 4096)
  dens <- data.frame(Payment = d$x, Density = d$y)
  ymax <- max(dens$Density)
  
  # Reference Markers
  markers <- data.frame(
    Name = factor(c("Observed total", "Predictive mean", "VaR 95%", "VaR 99%"),
                  levels = c("Observed total", "Predictive mean", "VaR 95%", "VaR 99%")),
    Value = c(actual, mu, var95, var99),
    Yline = ymax * 1.02,
    Ytext = ymax * c(1.22, 1.10, 1.22, 1.10))
  
  markers$Label <- paste0(markers$Name, "\n", formatC(markers$Value, format = "f", digits = 2, big.mark = ".", decimal.mark = ","))
  
  warna <- c("Observed total" = "#2E8B57","Predictive mean" = "#2F6CC0","VaR 95%" = "#D79216","VaR 99%" = "#C94B55")
  
  plot.risk <- ggplot(dens, aes(x = Payment, y = Density)) +
    geom_area(fill = "#CDD6E0", alpha = 0.70) +
    geom_area(data = subset(dens, Payment >= var95), fill = "#E3BE67", alpha = 0.75) +
    geom_area(data = subset(dens, Payment >= var99), fill = "#D97D82", alpha = 0.90) +
    geom_line(color = "#3F5F78", linewidth = 1.05) +
    geom_segment(data = markers,aes(x = Value, xend = Value, y = 0, yend = Yline, color = Name),
                 inherit.aes = FALSE, linewidth = 0.75, linetype = "dashed", alpha = 0.95) +
    geom_text(data = markers, aes(x = Value, y = Ytext, label = Label, color = Name),
              inherit.aes = FALSE, fontface = "bold", size = 4.2, lineheight = 0.95, show.legend = FALSE) +
    scale_color_manual(values = warna) +
    scale_x_continuous(
      labels = function(z) formatC(z, format = "f", digits = 0, big.mark = ".", decimal.mark = ","),
      breaks = scales::breaks_pretty(n = 8), expand = expansion(mult = c(0.015, 0.02))) +
    scale_y_continuous(
      labels = scales::label_number(accuracy = 0.0001, decimal.mark = ","),
      expand = expansion(mult = c(0, 0.02))) +
    coord_cartesian(ylim = c(0, ymax * 1.28), clip = "off") +
    labs(x = "Aggregate payment (million euro)", y = "Predictive density") +
    theme_minimal(base_size = 12) +
    theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(color = "#E8ECF1", linewidth = 0.35),
      axis.title = element_text(size = 12, color = "#2F343A"), axis.text = element_text(size = 10.5, color = "#5F6872"),
      plot.margin = margin(16, 18, 8, 8), legend.position = "none")
  print(plot.risk)})

#==================================================================
# 18. Diversification Benefit
# Thesis: Section 4.12.2 (Manfaat Diversifikasi)
#==================================================================
# 18a. Stand-Alone Risk Measures
lob.risk     <- lapply(total.lob, function(x) apply(x, 2, aggregate_risk))
sum.lob.risk <- t(vapply(lob.risk, rowSums, numeric(6)))
db.cols      <- c("VaR95", "TVaR95", "VaR99", "TVaR99")

# Table 4.41: Individual LOB Risk Measures (SLP-Independence)
individual.risk <- t(lob.risk$SLP_Independence[db.cols, ])
round(rbind(individual.risk, Total = colSums(individual.risk)), 2)

# 18b. Diversification Benefit
# Sum of Stand-Alone Risks as a Common Benchmark
standalone.risk <- sum.lob.risk[paste0(aggregate_results$Strategy, "_Independence"), db.cols, drop = FALSE]
portfolio.risk  <- as.matrix(aggregate_results[db.cols])

# Absolute and Relative Diversification Benefit
benefit.abs <- standalone.risk - portfolio.risk
benefit.pct <- 100 * benefit.abs / standalone.risk
colnames(benefit.pct) <- paste0("DB_", db.cols)

diversification_results <- data.frame(aggregate_results[1:2], benefit.pct)
rownames(diversification_results) <- NULL

# Table 4.42: Relative Diversification Benefit (%)
cbind(diversification_results[1:2], round(diversification_results[-(1:2)], 2))

#==================================================================
# 19. Tables and Numerical Examples ===============================
#==================================================================

#==================================================================
# 4.1 Persiapan Data
#==================================================================
# Table 4.1: Cumulative Paid Loss Triangle (Credit)
print(cbind(TY = raw.2[[1]], round(as.matrix(raw.2[-1]))), na.print = "-")

# Equation (4.1): Cumulative to Incremental
print(round(c(Y2014_DY1 = raw.2[[2]][1], Y2014_DY2 = raw.2[[3]][1], X2014_DY1 = raw.2[[2]][1],
              X2014_DY2 = raw.2[[3]][1] - raw.2[[2]][1]), 5))

# Table 4.2: Incremental Paid Loss Triangle (Credit)
Y.2 <- as.matrix(raw.2[-1])
X.2 <- cbind(Y.2[, 1], Y.2[, -1] - Y.2[, -ncol(Y.2)])
colnames(X.2) <- colnames(Y.2)
print(cbind(TY = raw.2[[1]], round(X.2)), na.print = "-")
rm(Y.2, X.2)

# Table 4.3: Historical Incremental Payments (Credit)
i <- c(1:3, 11:13, 46:47, 65:66)
print(data.frame(No = i, dat.2[i, c("TY", "DY", "CY", "CYc")], X = round(dat.2$X[i], 5)), row.names = FALSE)
rm(i)

#==================================================================
# 4.2 Analisis Karakteristik Data
#==================================================================
# Table 4.4 and Figures 4.1-4.2: Already in Section 2

# Equation (4.2): Average Payment Shares (TY2014-2019)
share.summary <- aggregate(Share ~ LOB, subset(eda.share, DY <= 3), sum)
print(data.frame(LOB = share.summary$LOB,DY1_DY3 = round(share.summary$Share, 2),
                 DY4_DY6 = round(100 - share.summary$Share, 2)), row.names = FALSE)
rm(share.summary)

#==================================================================
# 4.3 Skema Validasi Retrospektif
#==================================================================
# Table 4.5: Already in Section 3

# Validation Positions: CY2020
pos.2020 <- subset(dat.2, CY == 2020, select = c("TY", "DY", "CY"))
pos.2020 <- pos.2020[order(pos.2020$DY), ]

pos.2020$Validation <- pos.2020$DY %in%
  val.2$cell$DY[val.2$cell$CY == 2020]

print(pos.2020, row.names = FALSE)
rm(pos.2020)

#==================================================================
# 4.4 Estimasi Parameter Model Komponen
#==================================================================
# Fit Three Component Models Across Five Validation Folds (Credit)
fold.credit <- lapply(2020:2024, function(v) {
  train <- subset(dat.2, CY < v)
  list(GLMCC = lm(log(X) ~ factor(TY) + factor(DY), data = train),
       GLMHC = lm(log(X) ~ factor(TY) + log(DY) + DY, data = train),
       GLMCal = lm(log(X) ~ factor(DY) + CYc, data = train))})
names(fold.credit) <- paste0("CY", 2020:2024)
train.2020 <- subset(dat.2, CY < 2020)
w <- log(train.2020$X)

# Equation (4.3): Log-Payment Response Vector
i <- c(1, 2, 6, 7, 11, 21)
print(data.frame(No = i, train.2020[i, c("TY", "DY")], logX = round(w[i], 6)), row.names = FALSE)
rm(i)

# Equations (4.4)-(4.28): OLS and Lognormal Parameter Estimation
for (model in names(fold.credit[[1]])) {
  fit <- fold.credit[[1]][[model]]
  Z <- model.matrix(fit)
  rownames(Z) <- seq_len(nrow(Z))
  
  cat("\nCredit CY2020 -", model, "\n")
  print(round(Z[c(1, 2, 7, 8, 20, 21), , drop = FALSE], 6))
  print(round(crossprod(Z), 4))
  print(round(crossprod(Z, w), 6))
  print(round(solve(crossprod(Z), crossprod(Z, w)), 6))
  print(round(c(
    N = nrow(Z), p = ncol(Z), logX_first = w[1],
    Eta_first = unname(fitted(fit)[1]),
    Median_first = exp(unname(fitted(fit)[1])),
    Residual_first = unname(residuals(fit)[1]),
    RSS = deviance(fit),
    Variance_ML = deviance(fit) / nobs(fit),
    Sigma_ML = sqrt(deviance(fit) / nobs(fit))), 6))
}

# Tables 4.6-4.8: Component Parameters Across Five Folds
params <- list(
  GLMCC = c("(Intercept)", paste0("factor(TY)", 2015:2023), paste0("factor(DY)", 2:10)),
  GLMHC = c("(Intercept)", paste0("factor(TY)", 2015:2023), "log(DY)", "DY"),
  GLMCal = c("(Intercept)", paste0("factor(DY)", 2:10), "CYc"))

for (j in 1:3) {
  model <- names(params)[j]
  tab <- sapply(fold.credit, function(f) c(coef(f[[model]])[params[[model]]],
                                           Sigma_ML = sqrt(mean(residuals(f[[model]])^2))))
  cat("\nTable 4.", 5 + j, ": Credit ", model, "\n", sep = "")
  print(round(tab, 4), na.print = "-")
}
rm(fold.credit, train.2020, w, fit, Z, model, params, tab, j)

#==================================================================
# 4.5 Predictive Distribution dan Validasi Model Komponen
#==================================================================
# Equations (4.29)-(4.36): Credit TY2019-DY2 (CY2020)
train.2020 <- subset(dat.2, CY < 2020)
target.2020 <- subset(dat.2, CY == 2020 & TY == 2019 & DY == 2)

models.2020 <- list(
  GLMCC = lm(log(X) ~ factor(TY) + factor(DY), data = train.2020),
  GLMHC = lm(log(X) ~ factor(TY) + log(DY) + DY, data = train.2020),
  GLMCal = lm(log(X) ~ factor(DY) + CYc, data = train.2020))

eta <- sapply(models.2020, function(m) unname(predict(m, target.2020)))
sigma <- sapply(models.2020, function(m) sqrt(mean(residuals(m)^2)))
d <- dlnorm(target.2020$X, eta, sigma)

print(round(cbind(Eta = eta, Sigma = sigma, z = (log(target.2020$X) - eta) / sigma,
                  CDF = plnorm(target.2020$X, eta, sigma), NLS = -log(d)), 6))
print(formatC(d, format = "f", digits = 8), quote = FALSE)
rm(train.2020, target.2020, models.2020, eta, sigma, d)

# Table 4.9: Level-1 Validation Panel
i <- c(1, 2, 35)
lob <- c("Property", "Credit", "Liability")

for (l in 1:3) {
  val <- list(val.1, val.2, val.3)[[l]]
  d <- val$density[i, ]
  colnames(d) <- c("GLMCC", "GLMHC", "GLMCal")
  cat("\nTable 4.9 -", lob[l], "\n")
  print(data.frame(No = i, val$cell[i, c("CY", "TY", "DY")], X = round(val$cell$X[i], 3),
                   formatC(d, format = "e", digits = 3)), row.names = FALSE)
}

# Table 4.10: NLS Model Komponen
for (l in 1:3) {
  val <- list(val.1, val.2, val.3)[[l]]
  d <- val$nls[i, ]
  colnames(d) <- c("GLMCC", "GLMHC", "GLMCal")
  cat("\nTable 4.10 -", lob[l], "\n")
  print(data.frame(No = i, val$cell[i, c("CY", "TY", "DY")],
                   round(d, 4)), row.names = FALSE)
}

# Equation (4.37): Mean Validation NLS (Credit GLMCC)
print(round(c(Sum_NLS = sum(val.2$nls[, 1]), N = nrow(val.2$cell),
              Mean_NLS = mean(val.2$nls[, 1])), 4))
rm(i, lob, l, val, d)

# Table 4.11: Already in Section 3

#==================================================================
# 4.6 Strategi Marginal
#==================================================================
# 4.6.1 Best Model in the Validation Set (BMV)
# Equation (4.38): BMV Weights
print(rbind(Property = m1$bmv$weights, Credit = m2$bmv$weights,
            Liability = m3$bmv$weights))

# 4.6.2 Equally Weighted Ensemble (EW)
# Table 4.12: EW Density and NLS
i <- c(1, 2, 35)
lob <- c("Property", "Credit", "Liability")

for (l in 1:3) {
  val <- list(val.1, val.2, val.3)[[l]]
  d <- as.numeric(val$density %*% ew_weights)
  cat("\nTable 4.12 -", lob[l], "\n")
  print(data.frame(No = i, val$cell[i, c("CY", "TY", "DY")],
                   Density_EW = formatC(d[i], format = "e", digits = 4),
                   NLS_EW = round(-log(d[i]), 4)), row.names = FALSE)
}

# 4.6.3 Standard Linear Pool Ensemble (SLP)
# Equations (4.41)-(4.45): First MM Update (Credit)
d <- val.2$density
rho <- sweep(sweep(d, 2, ew_weights, "*"), 1, as.numeric(d %*% ew_weights), "/")
w.first <- colMeans(rho)

print(round(rbind(Responsibility_first_cell = rho[1, ],
                  Responsibility_sum = colSums(rho),
                  Weight_iteration1 = w.first,
                  Final_responsibility_sum = nrow(d) * m2$slp$weights), 6))

# Table 4.13: Initial and First MM Iteration (Credit)
nls <- cbind(Iteration0 = -log(as.numeric(d %*% ew_weights)),
             Iteration1 = -log(as.numeric(d %*% w.first)))

print(data.frame(No = i, val.2$cell[i, c("CY", "TY", "DY")],
                 round(nls[i, ], 4)), row.names = FALSE)
print(round(colMeans(nls), 4))

# Equation (4.43): First Iteration Density (Credit TY2019-DY2)
print(round(c(Density_iteration0 = sum(d[1, ] * ew_weights),
              Density_iteration1 = sum(d[1, ] * w.first)), 8))

# Table 4.14: SLP Weights (Already in Section 4)

# Table 4.15: SLP Density and NLS
for (l in 1:3) {
  val <- list(val.1, val.2, val.3)[[l]]
  m <- list(m1, m2, m3)[[l]]
  d <- as.numeric(val$density %*% m$slp$weights)
  cat("\nTable 4.15 -", lob[l], "\n")
  print(data.frame(No = i, val$cell[i, c("CY", "TY", "DY")],
                   Density_SLP = formatC(d[i], format = "e", digits = 4),
                   NLS_SLP = round(-log(d[i]), 4)), row.names = FALSE)
}

# Equation (4.46): SLP Density (Credit TY2019-DY2)
print(round(c(Credit_SLP_TY2019_DY2 = sum(val.2$density[1, ] * m2$slp$weights)), 8))

# 4.6.4 Accident and Development Period Adjusted Linear Pools (ADLP)
# Figure 4.4: Created Separately in Canva

# Equations (4.47)-(4.53): First MM Update for TY <= 2018 (Credit)
mature <- val.2$cell$TY <= 2018
d <- val.2$density[mature, , drop = FALSE]
rho <- sweep(sweep(d, 2, ew_weights, "*"), 1, as.numeric(d %*% ew_weights), "/")
w.first <- colMeans(rho)

print(round(rbind(Responsibility_TY2018_DY3 = rho[1, ],
                  Responsibility_sum = colSums(rho),
                  Weight_iteration1 = w.first,
                  Final_responsibility_sum = nrow(d) * m2$adlp$w1), 6))

# Table 4.16: MM Iterations for Credit Mature Group
nls <- cbind(Iteration0 = -log(as.numeric(d %*% ew_weights)),
             Iteration1 = -log(as.numeric(d %*% w.first)),
             Final = -log(as.numeric(d %*% m2$adlp$w1)))

i.group <- c(1, 2, nrow(d))
print(data.frame(No = i.group, val.2$cell[mature, c("CY", "TY", "DY")][i.group, ],
                 round(nls[i.group, ], 4)), row.names = FALSE)
print(round(rbind(Sum_NLS = colSums(nls), Mean_NLS = colMeans(nls)), 4))

# Equation (4.54): Combined ADLP Mean NLS (Credit, Split TY2018)
nls.second <- -log(as.numeric(val.2$density[!mature, ] %*% m2$adlp$w2))

print(round(c(N1 = sum(mature), N2 = sum(!mature),
              Sum_NLS1 = sum(nls[, "Final"]), Sum_NLS2 = sum(nls.second),
              Mean_NLS1 = mean(nls[, "Final"]), Mean_NLS2 = mean(nls.second),
              Mean_NLS_ADLP = (sum(nls[, "Final"]) + sum(nls.second)) / 35), 4))

# Table 4.17: ADLP Candidate Treaty-Year Splits
splits <- m1$adlp$table$split_TY
print(data.frame(Split_TY = splits,
                 Group1_N = sapply(splits, function(s) sum(val.1$cell$TY <= s)),
                 Property = round(m1$adlp$table$NLS, 4),
                 Credit = round(m2$adlp$table$NLS, 4),
                 Liability = round(m3$adlp$table$NLS, 4)), row.names = FALSE)

# Table 4.18: ADLP Mature-Group Weights (Already in Section 4)

# Table 4.19: ADLP Density and NLS
for (l in 1:3) {
  val <- list(val.1, val.2, val.3)[[l]]
  m <- list(m1, m2, m3)[[l]]
  mature.lob <- val$cell$TY <= m$adlp$split
  d <- as.numeric(val$density %*% m$adlp$w2)
  d[mature.lob] <- as.numeric(val$density[mature.lob, , drop = FALSE] %*% m$adlp$w1)
  
  cat("\nTable 4.19 -", lob[l], "\n")
  print(data.frame(No = i, val$cell[i, c("CY", "TY", "DY")],
                   Group = ifelse(mature.lob[i], 1, 2),
                   Density_ADLP = formatC(d[i], format = "e", digits = 4),
                   NLS_ADLP = round(-log(d[i]), 4)), row.names = FALSE)
}

# Equations (4.53), (4.55): ADLP Density Examples
print(round(c(Credit_ADLP_TY2018_DY3 = sum(val.2$density[2, ] * m2$adlp$w1),
              Liability_ADLP_TY2015_DY10 = sum(val.3$density[35, ] * m3$adlp$w1)), 8))

# 4.6.5 Hasil Bobot Strategi Marginal
# Table 4.20: Mean Validation NLS (Already in Section 4)

# Table 4.21: Final Marginal Strategy Weights
for (l in 1:3) {
  m <- list(m1, m2, m3)[[l]]
  cat("\nTable 4.21 -", lob[l], "\n")
  print(data.frame(Strategy = c("BMV", "EW", "SLP", "ADLP"),
                   TY_Group = c(rep("All TY", 3), paste0("TY <= ", m$adlp$split)),
                   round(rbind(m$bmv$weights, m$ew$weights,
                               m$slp$weights, m$adlp$w1), 4)), row.names = FALSE)
}

rm(i, lob, l, val, m, d, rho, w.first, nls, mature, i.group,
   nls.second, splits, mature.lob)

#==================================================================
# 4.7 Estimasi Ulang Model Komponen
#==================================================================
# Table 4.22: Refit Lognormal Regression Parameters
fits <- c(fitted1[1:3], fitted2[1:3], fitted3[1:3])
pars <- c("(Intercept)", paste0("factor(TY)", 2015:2024),
          paste0("factor(DY)", 2:11), "log(DY)", "DY", "CYc")

tab <- sapply(fits, function(f) setNames(coef(f)[pars], pars))
colnames(tab) <- paste0(rep(c("Pro", "Cre", "Lia"), each = 3), c("CC", "HC", "Cal"))
print(round(tab, 3), na.print = "-")

# Example: Credit GLMCC TY2023 Coefficient Before Rounding
print(round(c(Credit_CC_TY2023 = unname(coef(fitted2$model1)["factor(TY)2023"])), 6))
rm(fits, pars, tab)

# Equations (4.56)-(4.57): Credit TY2018-DY3 After Refit
r <- which(dat.2$TY == 2018 & dat.2$DY == 3)
eta <- sapply(fitted2[1:3], function(m) unname(predict(m, dat.2[r, ])))
sigma <- unlist(fitted2[4:6], use.names = FALSE)

print(round(cbind(Eta = eta, Sigma = sigma, z = (log(dat.2$X[r]) - eta) / sigma,
                  CDF = plnorm(dat.2$X[r], eta, sigma)), 6))
rm(r, eta, sigma)

# Table 4.23: Historical Component CDF
i <- c(1, 2, 65, 66)
lob <- c("Property", "Credit", "Liability")

for (l in 1:3) {
  dat <- list(dat.1, dat.2, dat.3)[[l]]
  fit <- list(fitted1, fitted2, fitted3)[[l]]
  eta <- sapply(fit[1:3], predict, newdata = dat)
  sigma <- unlist(fit[4:6], use.names = FALSE)
  F <- sapply(1:3, function(j) plnorm(dat$X, eta[, j], sigma[j]))
  colnames(F) <- c("GLMCC", "GLMHC", "GLMCal")
  
  cat("\nTable 4.23 -", lob[l], "\n")
  print(data.frame(No = i, dat[i, c("TY", "DY", "CY")], round(F[i, ], 6)), row.names = FALSE)
}
rm(i, lob, l, dat, fit, eta, sigma, F)

#==================================================================
# 4.8 Analisis Dependensi Historis
#==================================================================
# 4.8.1 Pembentukan PIT dan Pseudo-Observations
# Equations (4.58)-(4.60): Credit TY2014-DY1
print(data.frame(
  Strategy = c("SLP", "ADLP"),
  PIT = round(c(cdf.2$SLP_CDF[1], cdf.2$ADLP_CDF[1]), 6),
  Rank = c(rank(cdf.2$SLP_CDF)[1], rank(cdf.2$ADLP_CDF)[1]),
  Pseudo_Observation = round(c(u.slp[1, "Credit"], u.adlp[1, "Credit"]), 6)),
  row.names = FALSE)

# Table 4.24: Historical PIT (SLP and ADLP)
i <- c(1, 2, 65, 66)
lob <- c("Property", "Credit", "Liability")

for (l in 1:3) {
  cdf <- list(cdf.1, cdf.2, cdf.3)[[l]]
  cat("\nTable 4.24 -", lob[l], "\n")
  print(data.frame(No = i, cdf[i, c("TY", "DY", "CY")],
                   round(cdf[i, c("SLP_CDF", "ADLP_CDF")], 6)), row.names = FALSE)
}

# Table 4.25: Historical Pseudo-Observations
for (s in c("SLP", "ADLP")) {
  u <- if (s == "SLP") u.slp else u.adlp
  cat("\nTable 4.25 -", s, "\n")
  print(data.frame(No = i, dat.1[i, c("TY", "DY", "CY")],
                   round(u[i, ], 6)), row.names = FALSE)
}

# 4.8.2 Korelasi dan Uji Independensi
# Table 4.26: Property-Liability PIT Ranks (SLP)
ranks <- cbind(Property = rank(cdf.1$SLP_CDF), Liability = rank(cdf.3$SLP_CDF))
i <- c(1, 2, 66)
print(data.frame(dat.1[i, c("TY", "DY")], ranks[i, ]), row.names = FALSE)

# Equations (4.61)-(4.62): Kendall Tau and Spearman Rho
pairs.idx <- combn(nrow(ranks), 2)
signs <- (ranks[pairs.idx[1, ], 1] - ranks[pairs.idx[2, ], 1]) *
  (ranks[pairs.idx[1, ], 2] - ranks[pairs.idx[2, ], 2])

print(round(c(Pairs = ncol(pairs.idx), Concordant = sum(signs > 0),
              Discordant = sum(signs < 0),
              Kendall_tau = sum(sign(signs)) / ncol(pairs.idx),
              Sum_squared_rank_difference = sum((ranks[, 1] - ranks[, 2])^2),
              Spearman_rho = 1 - 6 * sum((ranks[, 1] - ranks[, 2])^2) /
                (nrow(ranks) * (nrow(ranks)^2 - 1))), 4))

# Tables 4.27-4.28: Already in Section 7
# Figure 4.5: Created Separately in Canva
rm(i, lob, l, cdf, s, u, ranks, pairs.idx, signs)

#==================================================================
# 4.9 Pemodelan Copula
#==================================================================
# 4.9.1 Estimasi Parameter Gaussian Copula
# Equations (4.66)-(4.68): Initial Gaussian Copula (ADLP)
R <- sin(pi * cor(u.adlp, method = "kendall") / 2)
z <- qnorm(u.adlp[1, ])
A <- solve(R) - diag(3)

print(round(R, 6))
print(round(cbind(u = u.adlp[1, ], z = z, Az = as.numeric(A %*% z)), 6))
print(round(solve(R), 6))
print(round(A, 6))
print(round(c(Det_R = det(R), Quadratic = as.numeric(t(z) %*% A %*% z),
              Log_density_initial = dCopula(matrix(u.adlp[1, ], nrow = 1),
                                            normalCopula(P2p(R), dim = 3, dispstr = "un"), log = TRUE),
              LogLik_initial = sum(dCopula(u.adlp,
                                           normalCopula(P2p(R), dim = 3, dispstr = "un"), log = TRUE))), 6))

# Table 4.29: Already in Section 9

# 4.9.2 Estimasi Parameter Student-t Copula
# Equations (4.70)-(4.72): Initial Student-t Copula (ADLP)
nu <- 4
y <- qt(u.adlp[1, ], df = nu)
quadratic <- as.numeric(t(y) %*% solve(R) %*% y)

terms <- c(
  Normalization = lgamma((nu + 3) / 2) + 2 * lgamma(nu / 2) -
    3 * lgamma((nu + 1) / 2) - 0.5 * log(det(R)),
  Multivariate = -(nu + 3) / 2 * log1p(quadratic / nu),
  Univariate = (nu + 1) / 2 * sum(log1p(y^2 / nu)))

print(round(cbind(y = y, Rinv_y = as.numeric(solve(R) %*% y)), 6))
print(round(c(Gamma_7_2 = gamma(3.5), Gamma_2 = gamma(2), Gamma_5_2 = gamma(2.5),
              Quadratic = quadratic, terms, Log_density_initial = sum(terms),
              LogLik_initial = sum(dCopula(u.adlp,
                                           tCopula(P2p(R), dim = 3, dispstr = "un", df = nu, df.fixed = TRUE),
                                           log = TRUE))), 6))
rm(R, z, A, nu, y, quadratic, terms)

# Table 4.30: Already in Section 9

# 4.9.3 Goodness of Fit Copula
# Table 4.31: Already in Section 10

# 4.9.4 Analisis Tail Dependence
# Equation (4.73): Student-t Tail Dependence (ADLP, Property-Liability)
rho <- unname(coef(fit.t.adlp)[2])
nu <- unname(coef(fit.t.adlp)["df"])
a <- -sqrt((nu + 1) * (1 - rho) / (1 + rho))

print(c(rho = rho, df = nu, Squared_argument = a^2, Argument = a,
        Student_t_CDF = pt(a, nu + 1), Lambda_L_U = 2 * pt(a, nu + 1)))
rm(rho, nu, a)

# Table 4.32: Already in Section 11

#==================================================================
# 4.10 Marginal Forecast CY2025
#==================================================================
# 4.10.1 Marginal Predictive Distribution
# Table 4.33: Property and Liability Predictive Means
for (l in c("Property", "Liability")) {
  cat("\nTable 4.33 -", l, "\n")
  print(data.frame(test[c("TY", "DY")], round(mean.2025[, l, ], 2)), row.names = FALSE)
}
rm(l)

# Equations (4.74)-(4.77): Credit TY2015-DY11
r <- which(test$TY == 2015 & test$DY == 11)
eta <- pred.2$eta[r, ]
sigma <- pred.2$sigma
mu <- exp(eta + sigma^2 / 2)

print(round(cbind(Eta = eta, Sigma = sigma, Mean = mu), 6))
print(round(c(ADLP_mean = sum(mu * pred.2$w$ADLP[r, ])), 6))

# Equation (4.78): Total Predictive Mean (Credit ADLP)
print(round(c(Predicted_total = sum(mean.2025[, "Credit", "ADLP"])), 5))

# Table 4.34: Already in Section 13

# 4.10.2 Evaluasi Kinerja Strategi Marginal
# Figures 4.8-4.10: Created Separately in Canva

# Equation (4.79): Marginal Density and NLS (Credit TY2015-DY11)
x <- actual.2025[r, "Credit"]
print(round(cbind(Density = dlnorm(x, eta, sigma),
                  CDF = plnorm(x, eta, sigma)), 6))
print(round(c(ADLP_density = unname(eval.2$density[r, "ADLP"]),
              ADLP_NLS = unname(eval.2$nls[r, "ADLP"]),
              EW_density = unname(eval.2$density[r, "EW"]),
              EW_NLS = unname(eval.2$nls[r, "EW"])), 9))

# Equation (4.80): CRPS Calculation (Credit ADLP)
F.credit <- function(z) {
  pred.2$w$ADLP[r, 1] * plnorm(z, eta[1], sigma[1]) +
    pred.2$w$ADLP[r, 2] * plnorm(z, eta[2], sigma[2]) +
    pred.2$w$ADLP[r, 3] * plnorm(z, eta[3], sigma[3])
}

z <- c(2, x, 4)
print(round(data.frame(z = z, CDF = F.credit(z), Realized_CDF = as.integer(z >= x),
                       Squared_difference = (F.credit(z) - as.integer(z >= x))^2), 6),
      row.names = FALSE)

integrals <- c(Below_actual = integrate(function(z) F.credit(z)^2, 0, x, rel.tol = 1e-8)$value,
               Above_actual = integrate(function(z) (1 - F.credit(z))^2, x, Inf, rel.tol = 1e-8)$value)
print(round(c(integrals, CRPS = sum(integrals)), 5))

# Equations (4.81)-(4.82): WAPE and Relative Bias (Credit ADLP)
print(round(c(Predicted_total = sum(mean.2025[, "Credit", "ADLP"]),
              Actual_total = sum(actual.2025[, "Credit"]),
              Absolute_error_sum = sum(abs(eval.2$error[, "ADLP"])),
              Signed_error_sum = sum(eval.2$error[, "ADLP"]),
              WAPE = 100 * sum(abs(eval.2$error[, "ADLP"])) / sum(actual.2025[, "Credit"]),
              Relative_Bias = 100 * sum(eval.2$error[, "ADLP"]) / sum(actual.2025[, "Credit"])), 5))

# Table 4.35: Already in Section 14
rm(r, eta, sigma, mu, x, z, F.credit, integrals)

#==================================================================
# 4.11 Joint Forecast CY2025
#==================================================================
# 4.11.1 Simulasi Joint Predictive Distribution
# Equations (4.83), (4.85): ADLP-Gaussian TY2015-DY11
r <- which(test$TY == 2015 & test$DY == 11)
print(round(rbind(z = z.example, u = u.example,
                  Payment = sim.joint$ADLP_Gaussian[1, , r]), 6))

# Equation (4.84): Credit Inverse Mixture CDF
q <- qnorm(u.example[2], pred.2$eta[r, ], pred.2$sigma)
mid <- mean(range(q))
F.credit <- function(x) sum(pred.2$w$ADLP[r, ] *
                              plnorm(x, pred.2$eta[r, ], pred.2$sigma))

print(round(cbind(Log_quantile = q, Payment_quantile = exp(q)), 6))
print(round(c(Lower_log = min(q), Upper_log = max(q),
              First_midpoint_log = mid, First_payment = exp(mid),
              First_CDF = F.credit(exp(mid)), Target_u = u.example[2],
              Final_payment = sim.joint$ADLP_Gaussian[1, "Credit", r],
              Final_CDF = F.credit(sim.joint$ADLP_Gaussian[1, "Credit", r])), 9))

rm(q, mid, F.credit)

# Equation (4.86): Credit Total Payment in Replication 1
print(data.frame(test[c("TY", "DY")],
                 Credit = round(sim.joint$ADLP_Gaussian[1, "Credit", ], 5)), row.names = FALSE)
print(round(c(Credit_total = unname(total.lob$ADLP_Gaussian[1, "Credit"])), 4))

# Tables 4.36-4.37: Already in Section 15

# 4.11.2 Evaluasi Kinerja Prediksi Multivariat
# Equation (4.87): JNLS ADLP-Gaussian TY2015-DY11
u <- sapply(1:3, function(l) marginal_cdf(actual.2025[, l], pred[[l]], "ADLP")[r])
d <- sapply(1:3, function(l) marginal_density(actual.2025[, l], pred[[l]], "ADLP")[r])
u <- pmin(pmax(u, 1e-10), 1 - 1e-10)
z <- qnorm(u)
R <- getSigma(fit.g.adlp@copula)

print(round(cbind(Actual = actual.2025[r, ], CDF = u, Density = d, z = z), 6))
print(round(c(Det_R = det(R),
              Quadratic = as.numeric(t(z) %*% (solve(R) - diag(3)) %*% z),
              Copula_density = dCopula(matrix(u, nrow = 1), fit.g.adlp@copula),
              JNLS_Gaussian = joint_nls[r, "ADLP_Gaussian"],
              JNLS_Independence = joint_nls[r, "ADLP_Independence"]), 6))

rm(u, d, z, R)

# Equation (4.88): Energy Score ADLP-Gaussian TY2015-DY11
x <- sim.joint$ADLP_Gaussian[, , r]
y <- actual.2025[r, ]
first <- sqrt(rowSums(sweep(x, 2, y, "-")^2))
second <- sqrt(rowSums((x[-nrow(x), , drop = FALSE] - x[-1, , drop = FALSE])^2))

print(round(rbind(Simulation1 = x[1, ], Simulation2 = x[2, ], Actual = y), 6))
print(round(c(Distance_actual_first = first[1], Distance_pair_first = second[1],
              A = mean(first), B = mean(second),
              ES = mean(first) - 0.5 * mean(second)), 5))

# Table 4.38: Already in Section 16
rm(r, x, y, first, second)

#==================================================================
# 4.12 Risiko dan Diversifikasi Portofolio
#==================================================================
# 4.12.1 Distribusi Pembayaran Agregat dan Pengukuran Risiko
# Example: ADLP-Gaussian TY2015-DY11, Replication 1
r <- which(test$TY == 2015 & test$DY == 11)
print(round(c(Position_total_replication1 = sum(sim.joint$ADLP_Gaussian[1, , r])), 6))
rm(r)

# Tables 4.39-4.40: Already in Section 17

# Equations (4.89)-(4.90): VaR99 and TVaR99 (SLP-Independence)
x <- sort(total.port$SLP_Independence)
h <- 1 + (length(x) - 1) * 0.99
k <- floor(h)
q <- x[k] + (h - k) * (x[k + 1] - x[k])

print(round(c(N = length(x), Mean = mean(x), SD = sd(x), Quantile_position = h,
              S_99000 = x[k], S_99001 = x[k + 1], Interpolation_fraction = h - k,
              VaR99 = q, Tail_N = sum(x >= q), Tail_sum = sum(x[x >= q]),
              TVaR99 = mean(x[x >= q])), 6), digits = 15)

# Figure 4.11: Created Separately in Canva

# 4.12.2 Manfaat Diversifikasi
# Table 4.41: Already in Section 18

# Example: Property Stand-Alone VaR99 (SLP-Independence)
x <- sort(total.lob$SLP_Independence[, "Property"])
print(round(c(S_99000 = x[k], S_99001 = x[k + 1],
              VaR99 = x[k] + (h - k) * (x[k + 1] - x[k])), 6))

# Equations (4.91)-(4.92): Diversification Benefit (SLP-Gaussian)
i <- which(aggregate_results$Strategy == "SLP" & aggregate_results$Copula == "Gaussian")

print(round(c(Standalone_sum = standalone.risk[i, "VaR99"],
              Portfolio_VaR99 = portfolio.risk[i, "VaR99"],
              Absolute_DB = benefit.abs[i, "VaR99"],
              Relative_DB_pct = benefit.pct[i, "DB_VaR99"]), 6))

# Table 4.42: Already in Section 18
rm(x, h, k, q, i)

#==================================================================
# 20. Appendix Outputs
#==================================================================
# Appendix 4: Lognormal Component Parameters (Property and Liability)
lob <- c("Property", "Credit", "Liability")

for (l in c(1, 3)) {
  dat <- list(dat.1, dat.2, dat.3)[[l]]
  for (v in 2020:2024) {
    train <- subset(dat, CY < v)
    fit <- list(GLMCC = lm(log(X) ~ factor(TY) + factor(DY), data = train),
                GLMHC = lm(log(X) ~ factor(TY) + log(DY) + DY, data = train),
                GLMCal = lm(log(X) ~ factor(DY) + CYc, data = train))
    pars <- c("(Intercept)", paste0("factor(TY)", 2015:(v - 1)),
              paste0("factor(DY)", 2:(v - 2014)), "log(DY)", "DY", "CYc")
    tab <- sapply(fit, function(m) c(setNames(coef(m)[pars], pars),
                                     Sigma_ML = sqrt(deviance(m) / nobs(m))))
    cat("\nAppendix 4 -", lob[l], "CY", v, "\n")
    print(round(tab, 6), na.print = "-")
  }
}

# Appendix 5: Complete Level-1 Validation Panels
for (l in 1:3) {
  val <- list(val.1, val.2, val.3)[[l]]
  i <- order(val$cell$CY, val$cell$TY, val$cell$DY)
  d <- val$density[i, ]
  nls <- val$nls[i, ]
  colnames(d) <- paste0("f_", c("CC", "HC", "Cal"))
  colnames(nls) <- paste0("NLS_", c("CC", "HC", "Cal"))
  
  cat("\nAppendix 5 -", lob[l], "\n")
  print(data.frame(val$cell[i, c("CY", "TY", "DY")],
                   formatC(d, format = "e", digits = 6), round(nls, 6)),
        row.names = FALSE)
}

# Appendix 6: Historical PIT and Pseudo-Observations
i <- order(dat.1$CY, dat.1$TY, dat.1$DY)

for (s in c("SLP", "ADLP")) {
  F <- cbind(Property = cdf.1[[paste0(s, "_CDF")]],
             Credit = cdf.2[[paste0(s, "_CDF")]],
             Liability = cdf.3[[paste0(s, "_CDF")]])
  u <- if (s == "SLP") u.slp else u.adlp
  colnames(F) <- paste0("F_", colnames(F))
  colnames(u) <- paste0("u_", colnames(u))
  
  cat("\nAppendix 6 -", s, "\n")
  print(data.frame(No = seq_along(i), dat.1[i, c("CY", "TY", "DY")],
                   round(F[i, ], 9), round(u[i, ], 8)), row.names = FALSE)
}

# Appendix 9: Inverse Mixture CDF (40 Bisection Iterations)
r <- which(test$TY == 2015 & test$DY == 11)
p <- pmin(pmax(u.example[2], 1e-12), 1 - 1e-12)
q <- qnorm(p, pred.2$eta[r, ], pred.2$sigma)
lo <- min(q)
hi <- max(q)

trace <- data.frame(Iteration = 1:40, Log_mid = numeric(40),
                    CDF = numeric(40), Updated_bound = character(40))

for (k in 1:40) {
  z <- (lo + hi) / 2
  cdf <- sum(pred.2$w$ADLP[r, ] * pnorm(z, pred.2$eta[r, ], pred.2$sigma))
  trace[k, 2:4] <- list(z, cdf, if (cdf < p) "Lower" else "Upper")
  if (cdf < p) lo <- z else hi <- z
}

# Table L9.2: First and Last Ten Iterations
trace[2:3] <- lapply(trace[2:3], function(x) formatC(x, format = "f", digits = 12))
print(trace[c(1:10, 31:40), ], row.names = FALSE)

# Final Bisection Result
print(c(Lower40 = lo, Upper40 = hi, Width40 = hi - lo,
        Inverse_CDF = exp((lo + hi) / 2),
        Saved_payment = sim.joint$ADLP_Gaussian[1, "Credit", r]), digits = 16)

# Appendix 10: Cellwise Marginal NLS and CRPS
for (metric in c("nls", "crps")) {
  for (l in 1:3) {
    ev <- list(eval.1, eval.2, eval.3)[[l]]
    cat("\nAppendix 10 -", lob[l], toupper(metric), "\n")
    print(data.frame(test[c("TY", "DY")], round(ev[[metric]], 4)), row.names = FALSE)
  }
}

# Appendix 10: Cellwise Joint JNLS and Energy Score
print(data.frame(test[c("TY", "DY")], round(joint_nls, 4)), row.names = FALSE)
print(data.frame(test[c("TY", "DY")], round(joint_es, 4)), row.names = FALSE)

rm(lob, l, dat, v, train, fit, pars, tab, val, i, d, nls, s, F, u,
   r, p, q, lo, hi, trace, k, z, cdf, metric, ev)

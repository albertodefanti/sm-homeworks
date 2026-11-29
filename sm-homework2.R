df <- read.table("Houses.dat.txt", header = TRUE)
df <- subset(df, select = -case)

head(df)
summary(df)
sapply(df, sd)
table(df$new)

cor_mat <- cor(df)
cov_mat <- cov(df)
round(cor_mat, 3)


library(corrplot)
corrplot(cor_mat, method = "color", type = "upper", 
         addCoef.col = "black", tl.col = "black", diag = FALSE)

pairs(df, pch = 19, col = rgb(0, 0, 1, 0.5))


par(mfrow = c(1, 4))
boxplot(taxes ~ new, data = df, main = "Taxes vs. New", xlab = "New", ylab
        = "Taxes")
boxplot(size ~ new, data = df, main = "Size vs. New", xlab = "New", ylab =
          "Size")
2
boxplot(beds ~ new, data = df, main = "Beds vs. New", xlab = "New", ylab =
          "Beds")
boxplot(baths ~ new, data = df, main = "Baths vs. New", xlab = "New", ylab
        = "Baths")
par(mfrow = c(1, 1))


#------------------------------------------------------------------------------
#   2
#------------------------------------------------------------------------------
trivial_mod <- lm(price ~ 1, data = df)
full_mod <- lm(price ~ .^2, data = df)
# Comparing different stepwise procedures
# AIC
back_aic <- step(full_mod, direction = "backward", trace = 0)

fwd_aic <- step(trivial_mod, 
                scope = list(lower = trivial_mod, upper = full_mod), 
                direction = "forward", 
                trace = 0)

both_aic <- step(trivial_mod, 
                 scope = list(lower = trivial_mod, upper = full_mod), 
                 direction = "both", 
                 trace = 0)

# BIC
back_bic <- step(full_mod, direction = "backward", trace = 0, k = log(nrow(df)))

fwd_bic <- step(trivial_mod, 
                scope = list(lower = trivial_mod, upper = full_mod), 
                direction = "forward", 
                trace = 0,
                k = log(nrow(df)))

both_bic <- step(trivial_mod, 
                 scope = list(lower = trivial_mod, upper = full_mod), 
                 direction = "both", 
                 trace = 0,
                 k = log(nrow(df)))

# Selected formulas
formula(back_aic)
formula(fwd_aic)
formula(both_aic)
formula(both_bic)


models <- list(back_aic=back_aic,
               fwd_aic=fwd_aic,
               both_aic=both_aic,
               back_bic=back_bic,
               fwd_bic=fwd_bic,
               both_bic=both_bic)

data.frame(
  Params = sapply(models, function(m) length(coef(m))),
  Deviance = round(sapply(models, deviance), 4),
  AIC = round(sapply(models, AIC), 2),
  BIC = round(sapply(models, BIC), 2)
)


anova(both_bic, back_aic)

# is this just leading to overfitting? Leave one out CV
loocv_rmse <- function(mod) {
  sqrt(mean((residuals(mod) / (1 - hatvalues(mod)))^2))
}

loocv_rmse(both_bic)
loocv_rmse(back_aic)

# it is just overfitting! both_bic predicts better and is more explainable
#------------------------------------------------------------------------------
#   3
#------------------------------------------------------------------------------

best_linear_model <- both_aic
formula(model)
#diagnostic plots
par(mfrow = c(2, 2))
plot(best_linear_model)
par(mfrow = c(1, 1))

#------------------------------------------------------------------------------
#   4
#------------------------------------------------------------------------------

n <- nrow(df)

# with log link function
null_gamma_log <- glm(price ~ 1, data = df, family = Gamma(link = "log"))
full_gamma_log <- glm(price ~ .^2, data = df, family = Gamma(link = "log"))

back_log_aic <- step(full_gamma_log, direction = "backward", trace = 0, scope = formula(null_gamma_log))
fwd_log_aic  <- step(null_gamma_log, scope = list(lower = null_gamma_log, upper = full_gamma_log), 
                      direction = "forward", trace = 0)
both_log_aic <- step(null_gamma_log, scope = list(lower = null_gamma_log, upper = full_gamma_log), 
                     direction = "both", trace = 0)

back_log_bic <- step(full_gamma_log, direction = "backward", trace = 0, scope = formula(null_gamma_log), k=log(n))
fwd_log_bic  <- step(null_gamma_log, scope = list(lower = null_gamma_log, upper = full_gamma_log), 
                     direction = "forward", trace = 0, k=log(n))
both_log_bic  <- step(null_gamma_log, scope = list(lower = null_gamma_log, upper = full_gamma_log), 
                      direction = "both", k = log(n), trace = 0)

# with id link function
null_gamma_id <- glm(price ~ 1, data = df, family = Gamma(link = "identity"))
full_gamma_id <- glm(price ~ .^2, data = df, family = Gamma(link = "identity"))

back_id_aic <- step(full_gamma_id, direction = "backward", trace = 0, scope = formula(null_gamma_id))
fwd_id_aic  <- step(null_gamma_id, scope = list(lower = null_gamma_id, upper = full_gamma_id), 
                     direction = "forward", trace = 0)
both_id_aic <- step(null_gamma_id, scope = list(lower = null_gamma_id, upper = full_gamma_id), 
                     direction = "both", trace = 0)

back_id_bic <- step(full_gamma_id, direction = "backward", trace = 0, scope = formula(null_gamma_id), k=log(n))
fwd_id_bic  <- step(null_gamma_id, scope = list(lower = null_gamma_id, upper = full_gamma_id), 
                     direction = "forward", trace = 0, k=log(n))
both_id_bic  <- step(null_gamma_id, scope = list(lower = null_gamma_id, upper = full_gamma_id), 
                      direction = "both", k = log(n), trace = 0)

models <- list(
  back_log_aic=back_log_aic,
  fwd_log_aic=fwd_log_aic,
  both_log_aic=both_log_aic,
  back_log_bic=back_log_bic,
  fwd_log_bic=fwd_log_bic,
  both_log_bic=both_log_bic,
  back_id_aic=back_id_aic,
  fwd_id_aic=fwd_id_aic,
  both_id_aic=both_id_aic,
  back_id_bic=back_id_bic,
  fwd_id_bic=fwd_id_bic,
  both_id_bic=both_id_bic
)

data.frame(
  Params = sapply(models, function(m) length(coef(m))),
  Deviance = round(sapply(models, deviance), 4),
  AIC = round(sapply(models, AIC), 2),
  BIC = round(sapply(models, BIC), 2)
)

fwd_id_bic

#------------------------------------------------------------------------------
#5
#------------------------------------------------------------------------------
best_glm_model <- both_id_bic

par(mfrow = c(2, 2))
plot(best_glm_model)
par(mfrow = c(1, 1))

data.frame(
  Model = c("best_linear_model", "best_glm_model"),
  Params = c(length(coef(best_linear_model)), length(coef(best_glm_model))),
  AIC = round(c(AIC(best_linear_model), AIC(best_glm_model)), 2),
  BIC = round(c(BIC(best_linear_model), BIC(best_glm_model)), 2)
)

#------------------------------------------------------------------------------
#------------------------------------------------------------------------------
#                             Exercise 2
#------------------------------------------------------------------------------
#------------------------------------------------------------------------------
#------------------------------------------------------------------------------
# 1
#------------------------------------------------------------------------------
library(ISLR2)
data("Bikeshare", package = "ISLR2")

# 1. Continuous variables (bikers, temp)
cont_vars <- Bikeshare[, c("bikers", "temp")]

cont_summary <- t(sapply(cont_vars, function(x) {
  c(
    Min      = min(x),
    `1st Qu.`= unname(quantile(x, 0.25)),
    Median   = median(x),
    Mean     = mean(x),
    `3rd Qu.`= unname(quantile(x, 0.75)),
    Max      = max(x),
    SD       = sd(x)
  )
}))

round(cont_summary, 2)

# 2. Categorical variables (mnth, hr, workingday, weathersit)
cat_vars <- c("mnth", "hr", "workingday", "weathersit")

cat_summaries <- lapply(cat_vars, function(var) {
  tab <- table(Bikeshare[[var]])
  prop <- prop.table(tab) * 100
  data.frame(
    Category   = names(tab),
    Count      = as.vector(tab),
    Percentage = round(as.vector(prop), 2),
    row.names  = NULL
  )
})
names(cat_summaries) <- cat_vars
cat_summaries

layout(matrix(c(1, 1,
                2, 3), nrow = 2, byrow = TRUE), heights = c(1, 1.1))

# --- Panel 1: Temperature by Month
par(mar = c(3.5, 4.5, 3, 1.5))
boxplot(temp ~ mnth, data = Bikeshare,
        pch = 16, cex = 0.5, las = 1, bty = "l",
        xlab = "", ylab = "Normalized Temp",
        main = "Temperature by Month")

# --- Panel 2: Temperature by Hour
par(mar = c(4.5, 4.5, 3, 1.5))
hrs <- 0:23
mean_t <- tapply(Bikeshare$temp, Bikeshare$hr, mean)
q25_t  <- tapply(Bikeshare$temp, Bikeshare$hr, quantile, probs = 0.25)
q75_t  <- tapply(Bikeshare$temp, Bikeshare$hr, quantile, probs = 0.75)

plot(hrs, mean_t, type = "n", ylim = c(0, 1),
     xaxt = "n", las = 1, bty = "l",
     xlab = "Hour of Day", ylab = "Normalized Temp",
     main = "Temperature by Hour")
polygon(c(hrs, rev(hrs)), c(q25_t, rev(q75_t)),
        col = rgb(0.99, 0.55, 0.35, alpha = 0.3), border = NA)
lines(hrs, mean_t, lwd = 2)
points(hrs, mean_t, pch = 16, cex = 0.7)
axis(1, at = seq(0, 23, by = 3))

# --- Panel 3: Temperature by Weather 
par(mar = c(5.5, 4.5, 3, 1.5))
bp <- boxplot(temp ~ weathersit, data = Bikeshare,
              xaxt = "n", las = 1, bty = "l",
              pch = 16, cex = 0.5,
              xlab = "", ylab = "Normalized Temp",
              main = "Temperature by Weather")
text(x = 1:4, y = par("usr")[3] - 0.06,
     labels = bp$names, srt = 25, adj = 1, xpd = TRUE, cex = 0.85)

par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)


#------------------------------------------------------------------------------
# 3
#------------------------------------------------------------------------------
model_pois <- glm(bikers~mnth+hr+workingday+temp+weathersit, data=Bikeshare,
                  family= poisson(link = "log"))

exp(coef(model_pois))

#------------------------------------------------------------------------------
# 4
#------------------------------------------------------------------------------
library(lme4)
model_pois_random <- glmer(bikers ~ hr + workingday + temp + weathersit + (1 | mnth),
                   data = Bikeshare,
                   family = poisson(link = "log"))

ranef(model_pois_random)$mnth

data.frame(
  Model = c("model_pois", "model_pois_random"),
  Params = c(length(coef(model_pois)), length(fixef(model_pois_random))+1),
  AIC = round(c(AIC(model_pois), AIC(model_pois_random)), 2),
  BIC = round(c(BIC(model_pois), BIC(model_pois_random)), 2)
)
#------------------------------------------------------------------------------
# 5
#------------------------------------------------------------------------------
library(MASS)
model_negbinomial <- glm.nb(bikers~mnth+hr+workingday+temp+weathersit, 
                            data=Bikeshare)

c(Mean = mean(Bikeshare$ bikers), Variance = var(Bikeshare$ bikers),
  Ratio = var(Bikeshare$ bikers) / mean(Bikeshare$ bikers))
  
data.frame(
  Model = c("model_pois", "model_pois_random", "model_negbinomial"),
  Params = c(length(coef(model_pois)), length(fixef(model_pois_random)), length(coef(model_negbinomial))+1),
  AIC = round(c(AIC(model_pois), AIC(model_pois_random), AIC(model_negbinomial)), 2),
  BIC = round(c(BIC(model_pois), BIC(model_pois_random), BIC(model_negbinomial)), 2)
)




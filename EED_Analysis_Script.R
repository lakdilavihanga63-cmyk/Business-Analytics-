

library(moments)   
library(car)       

# ---- 0. IMPORT AND VALIDATE DATA -----------------------------
df <- read.csv("EED.csv", stringsAsFactors = FALSE)
str(df)
summary(df)
colSums(is.na(df))                 
table(df$Orientation)             

# ============================================================
# TASK 3: CENTRAL TENDENCY ANALYSIS
# ============================================================
vars4 <- c("Cooling_Load", "Surface_Area", "Wall_Area", "Roof_Area")

get_mode <- function(x) {
  ux <- unique(x)
  tab <- tabulate(match(x, ux))
  ux[tab == max(tab)]
}

for (v in vars4) {
  x <- df[[v]]
  cat("\n----", v, "----\n")
  cat("Mean:", mean(x), "\n")
  cat("Median:", median(x), "\n")
  cat("Mode(s):", head(get_mode(x), 5), "\n")
  cat("SD:", sd(x), "  Variance:", var(x), "\n")
  cat("Min:", min(x), "Max:", max(x), "Range:", max(x)-min(x), "\n")
  cat("Q1:", quantile(x,0.25), "Q3:", quantile(x,0.75), "IQR:", IQR(x), "\n")
  cat("Skewness:", skewness(x), "  Excess Kurtosis:", kurtosis(x)-3, "\n")
  cat("CV%:", sd(x)/mean(x)*100, "\n")
}

# Bell-curve (histogram + fitted normal curve) charts
par(mfrow = c(2,2))
for (v in vars4) {
  x <- df[[v]]
  hist(x, breaks = 20, freq = FALSE, main = paste("Distribution of", v),
       xlab = v, col = "lightblue")
  curve(dnorm(x, mean = mean(df[[v]]), sd = sd(df[[v]])),
        add = TRUE, col = "red", lwd = 2)
  abline(v = mean(x), col = "black", lty = 2)
}
par(mfrow = c(1,1))

df$Orientation <- factor(df$Orientation, levels = c("N","S","E","W"))

aggregate(Cooling_Load ~ Orientation, data = df,
          FUN = function(x) c(mean = mean(x), sd = sd(x), median = median(x)))


by(df$Cooling_Load, df$Orientation, shapiro.test)

# Homogeneity of variance
leveneTest(Cooling_Load ~ Orientation, data = df)

# One-way ANOVA
anova_model <- aov(Cooling_Load ~ Orientation, data = df)
summary(anova_model)

# Effect size (eta squared)
ss <- summary(anova_model)[[1]]$`Sum Sq`
eta_sq <- ss[1] / sum(ss)
cat("Eta squared:", eta_sq, "\n")

kruskal.test(Cooling_Load ~ Orientation, data = df)

# Graphical analysis
boxplot(Cooling_Load ~ Orientation, data = df, col = c("#4C72B0","#55A868","#C44E52","#8172B2"),
        main = "Cooling Load by Building Orientation", xlab = "Orientation", ylab = "Cooling Load (BTU)")


predictors <- c("Surface_Area","Wall_Area","Roof_Area")

# --- Normality testing (Shapiro-Wilk) ---
shapiro.test(df$Cooling_Load)
for (v in predictors) print(shapiro.test(df[[v]]))

# --- Correlation analysis ---
for (v in predictors) {
  cat("\n---", v, "vs Cooling_Load ---\n")
  print(cor.test(df[[v]], df$Cooling_Load, method = "pearson"))
  print(cor.test(df[[v]], df$Cooling_Load, method = "spearman"))
}

# --- Simple linear regressions ---
for (v in predictors) {
  cat("\n=== Simple regression: Cooling_Load ~", v, "===\n")
  f <- as.formula(paste("Cooling_Load ~", v))
  print(summary(lm(f, data = df)))
}

# --- Check for multicollinearity before multiple regression ---
cor(df[, predictors])
identical_check <- max(abs(df$Surface_Area - (2*df$Roof_Area + df$Wall_Area)))
cat("Max |Surface_Area - (2*Roof_Area + Wall_Area)| =", identical_check, "\n")


full_model <- lm(Cooling_Load ~ Surface_Area + Wall_Area + Roof_Area, data = df)
summary(full_model)     
alias(full_model)       

# Variance Inflation Factor check (will error/report Inf due to the identity)
tryCatch(print(vif(full_model)), error = function(e) print(e))


multi_model <- lm(Cooling_Load ~ Wall_Area + Roof_Area, data = df)
summary(multi_model)
vif(multi_model)        

# --- Scatter plots with regression lines ---
par(mfrow = c(1,3))
for (v in predictors) {
  plot(df[[v]], df$Cooling_Load, main = paste(v, "vs Cooling Load"),
       xlab = v, ylab = "Cooling Load", pch = 16, col = rgb(0,0,1,0.3))
  abline(lm(df$Cooling_Load ~ df[[v]]), col = "black", lwd = 2)
}
par(mfrow = c(1,1))

# --- Regression diagnostics for the final multiple regression model ---
par(mfrow = c(2,2))
plot(multi_model)        #
par(mfrow = c(1,1))



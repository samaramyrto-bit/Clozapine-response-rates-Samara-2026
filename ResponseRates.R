#load libraries
library(readxl)
library(meta)

#import data

library(readxl)
response20 <- read_excel("C://Users//mysad//Downloads//Response//response20.xlsx")
View(response20)

response20_clean <- subset(response20, 
                           e1 >= 0 & n1 >= 0 & 
                             e1 %% 1 == 0 & n1 %% 1 == 0 & 
                             !is.na(e1) & !is.na(n1))

# Ensure e1 <= n1 (no impossible counts)
response20_clean <- subset(response20_clean, e1 <= n1)


response20_clean$TRS <- factor(response20_clean$TRS ,levels=0:1, labels=c("non Treatment-Resistant Schizophrenia","Treatment-Resistant Scizophrenia" ))


pes.glmm <- metaprop(
  event = e1,
  n = n1,
  studlab = study,
  sm = "PLOGIT",
  method = "GLMM",
  random = TRUE,
  data = response20_clean, subgroup = TRS
)


summary (pes.glmm)

# Create and save forest plot as png
png("forest_plot_rr20TRS.png", width = 16, height = 12, units = "in", res = 300)  # High-res (300 DPI)

forest(pes.glmm,
       layout = "JAMA",
       leftcols = c("studlab", "effect", "ci"),
       rightcols = "n",
       digits = 2,
       col.square.lines = "grey",
       col.square = "grey",
       col.diamond = "black",
       fontsize = 8,
       spacing = 0.7,
       test.overall.random = TRUE,
       test.effect.subgroup.random = TRUE,
       label.right = NULL,
       label.left = NULL,
       subgroup.name = "")

dev.off()  # Close the png

###TRS4 groups

library(readxl)
response20 <- read_excel("C://Users//mysad//Downloads//Response//response20.xlsx")
View(response20)

response20_clean <- subset(response20, 
                           e1 >= 0 & n1 >= 0 & 
                             e1 %% 1 == 0 & n1 %% 1 == 0 & 
                             !is.na(e1) & !is.na(n1))

# Ensure e1 <= n1 (no impossible counts)
response20_clean <- subset(response20_clean, e1 <= n1)




response20_clean$TRS4 <- factor(response20_clean$TRS4 ,levels=-1:3, labels=c("First-episode Schizophrenia", "Chronic patients; non Treatment-Resistant Schizophrenia"
                                                                             ,"One failed prior antipsychotic trial", "Two failed prior antipsychotict trials", "Ultra-treatment-resistant Schizophrenia"  ))

pes.glmm <- metaprop(
  event = e1,
  n = n1,
  studlab = study,
  sm = "PLOGIT",
  method = "GLMM",
  random = TRUE,
  data = response20_clean, subgroup = TRS4
)

summary (pes.glmm)

# Create and save forest plot as png
png("forest_plot_rr20foursubgroups.png", width = 16, height = 12, units = "in", res = 300)  # High-res (300 DPI)

forest(pes.glmm,
       layout = "JAMA",
       leftcols = c("studlab", "effect", "ci"),
       rightcols = "n",
       digits = 2,
       col.square.lines = "grey",
       col.square = "grey",
       col.diamond = "black",
       fontsize = 8,
       spacing = 0.7,
       test.overall.random = TRUE,
       test.effect.subgroup.random = TRUE,
       label.right = NULL,
       label.left = NULL)

dev.off()
######change the plot
###TRS4 groups

library(readxl)
response20 <- read_excel("C://Users//mysad//Downloads//Response//response20.xlsx")
View(response20)

response20_clean <- subset(response20, 
                           e1 >= 0 & n1 >= 0 & 
                             e1 %% 1 == 0 & n1 %% 1 == 0 & 
                             !is.na(e1) & !is.na(n1))

# Ensure e1 <= n1 (no impossible counts)
response20_clean <- subset(response20_clean, e1 <= n1)
# Your original factor definition
response20_clean$TRS4 <- factor(response20_clean$TRS4,
                                levels = -1:3,
                                labels = c("First-episode Schizophrenia",
                                           "Chronic patients; non Treatment-Resistant Schizophrenia",
                                           "One failed prior antipsychotic trial", 
                                           "Two failed prior antipsychotic trials",
                                           "Ultra-treatment-resistant Schizophrenia"))

# Create the meta-analysis WITHOUT subgroup first
pes.glmm <- metaprop(
  event = e1,
  n = n1, 
  studlab = study,
  sm = "PLOGIT",
  method = "GLMM",
  random = TRUE,
  data = response20_clean
  # Note: subgroup parameter removed here
)

# Now use update.meta to add subgroup with clean labels
pes.glmm_clean <- update(pes.glmm,
                         subgroup = TRS4,
                         subgroup.name = "")  # Empty subgroup name

# Create plots with the updated object
png("forest_plot_rr20foursubgroups.png", width = 16, height = 12, units = "in", res = 300)
forest(pes.glmm_clean,
       layout = "JAMA",
       leftcols = c("studlab", "effect", "ci"),
       rightcols = "n",
       digits = 2,
       col.square.lines = "grey",
       col.square = "grey",
       col.diamond = "black", 
       fontsize = 8,
       spacing = 0.7,
       test.overall.random = TRUE,
       test.effect.subgroup.random = TRUE,
       label.right = NULL,
       label.left = NULL)
dev.off()

pdf("forest_plot_rr20foursubgroups.pdf", width = 16, height = 12)
forest(pes.glmm_clean,
       layout = "JAMA", 
       leftcols = c("studlab", "effect", "ci"),
       rightcols = "n",
       digits = 2,
       col.square.lines = "grey",
       col.square = "grey",
       col.diamond = "black",
       fontsize = 8,
       spacing = 0.7,
       test.overall.random = TRUE,
       test.effect.subgroup.random = TRUE,
       label.right = NULL,
       label.left = NULL)
dev.off()

###age subgroup
library(readxl)
response20 <- read_excel("C://Users//mysad//Downloads//Response//response20.xlsx")
View(response20)

response20_clean <- subset(response20, 
                           e1 >= 0 & n1 >= 0 & 
                             e1 %% 1 == 0 & n1 %% 1 == 0 & 
                             !is.na(e1) & !is.na(n1))

# Ensure e1 <= n1 (no impossible counts)
response20_clean <- subset(response20_clean, e1 <= n1)




response20_clean$AgeGroup <- factor(response20_clean$AgeGroup ,levels=0:2, labels=c("Adult patients"
                                                                                    ,"Children and adolescents", "Elderly patients" ))

pes.glmm <- metaprop(
  event = e1,
  n = n1,
  studlab = study,
  sm = "PLOGIT",
  method = "GLMM",
  random = TRUE,
  data = response20_clean, subgroup = AgeGroup
)

summary (pes.glmm)

# Create and save forest plot as png
png("forest_plot_rr20ageGroups.png", width = 16, height = 12, units = "in", res = 300)  # High-res (300 DPI)

forest(pes.glmm,
       layout = "JAMA",
       leftcols = c("studlab", "effect", "ci"),
       rightcols = "n",
       digits = 2,
       col.square.lines = "grey",
       col.square = "grey",
       col.diamond = "black",
       fontsize = 8,
       spacing = 0.7,
       test.overall.random = TRUE,
       test.effect.subgroup.random = TRUE,
       label.right = NULL,
       label.left = NULL,subgroup.name = ""
)

dev.off()

###short long
library(readxl)
response20 <- read_excel("C://Users//mysad//Downloads//Response//response20.xlsx")
View(response20)

response20_clean <- subset(response20, 
                           e1 >= 0 & n1 >= 0 & 
                             e1 %% 1 == 0 & n1 %% 1 == 0 & 
                             !is.na(e1) & !is.na(n1))

# Ensure e1 <= n1 (no impossible counts)
response20_clean <- subset(response20_clean, e1 <= n1)




response20_clean$Duration <- factor(response20_clean$Duration ,levels=1:2, labels=c("Short-term data"
                                                                                    ,"Long-term data" ))

pes.glmm <- metaprop(
  event = e1,
  n = n1,
  studlab = study,
  sm = "PLOGIT",
  method = "GLMM",
  random = TRUE,
  data = response20_clean, subgroup = Duration
)

summary (pes.glmm)

# Create and save forest plot as png
png("forest_plot_rr20ShortLong.png", width = 16, height = 12, units = "in", res = 300)  # High-res (300 DPI)

forest(pes.glmm,
       layout = "JAMA",
       leftcols = c("studlab", "effect", "ci"),
       rightcols = "n",
       digits = 2,
       col.square.lines = "grey",
       col.square = "grey",
       col.diamond = "black",
       fontsize = 8,
       spacing = 0.7,
       test.overall.random = TRUE,
       test.effect.subgroup.random = TRUE,
       label.right = NULL,
       label.left = NULL)

dev.off()

### only ITT

library(readxl)
library(meta)

#import data

library(readxl)
response20 <- read_excel("C://Users//mysad//Downloads//Response//response20.xlsx")
View(response20)

response20_clean <- subset(response20, 
                           e1 >= 0 & Nr >= 0 & 
                             e1 %% 1 == 0 & Nr %% 1 == 0 & 
                             !is.na(e1) & !is.na(Nr))

# Ensure e1 <= n1 (no impossible counts)
response20_clean <- subset(response20_clean, e1 <= Nr)


response20_clean$TRS <- factor(response20_clean$TRS ,levels=0:1, labels=c("non Treatment-Resistant Schizophrenia","Treatment-Resistant Scizophrenia" ))


pes.glmm <- metaprop(
  event = e1,
  n = Nr,
  studlab = study,
  sm = "PLOGIT",
  method = "GLMM",
  random = TRUE,
  data = response20_clean, subgroup = TRS
)


summary (pes.glmm)

# Create and save forest plot as png
png("forest_plot_rr20TRSitt_only.png", width = 16, height = 12, units = "in", res = 300)  # High-res (300 DPI)

forest(pes.glmm,
       layout = "JAMA",
       leftcols = c("studlab", "effect", "ci"),
       rightcols = "n",
       digits = 2,
       col.square.lines = "grey",
       col.square = "grey",
       col.diamond = "black",
       fontsize = 8,
       spacing = 0.7,
       test.overall.random = TRUE,
       test.effect.subgroup.random = TRUE,
       label.right = NULL,
       label.left = NULL)

dev.off()  # Close the png







#metareg

#example of meta-regression (age)
library(metafor)

response20_clean$age <- as.numeric(as.character(response20_clean$`age`))
mreg1 <- rma.glmm(measure="PLO", xi=response20_clean$e1, ni=response20_clean$n1, mods = ~ response20_clean$age)
mreg1

#meta-regression (panss baseline)
library(metafor)

response20_clean$PANSS_base <- as.numeric(as.character(response20_clean$`PANSS_base`))
mreg1 <- rma.glmm(measure="PLO", xi=response20_clean$e1, ni=response20_clean$n1, mods = ~ response20_clean$PANSS_base)
mreg1

#meta-regression (year)
library(metafor)

response20_clean$year <- as.numeric(as.character(response20_clean$`year`))
mreg1 <- rma.glmm(measure="PLO", xi=response20_clean$e1, ni=response20_clean$n1, mods = ~ response20_clean$year)
mreg1

#meta-regression (perc males)
library(metafor)

response20_clean$perc_males <- as.numeric(as.character(response20_clean$`perc_males`))
mreg1 <- rma.glmm(measure="PLO", xi=response20_clean$e1, ni=response20_clean$n1, mods = ~ response20_clean$perc_males)
mreg1


#meta-regression (dose)
library(metafor)

response20_clean$dose <- as.numeric(as.character(response20_clean$`dose`))
mreg1 <- rma.glmm(measure="PLO", xi=response20_clean$e1, ni=response20_clean$n1, mods = ~ response20_clean$dose)
mreg1

#meta-regression (trial duration)
library(metafor)

response20_clean$Duration_weeks <- as.numeric(as.character(response20_clean$`Duration_weeks`))
mreg1 <- rma.glmm(measure="PLO", xi=response20_clean$e1, ni=response20_clean$n1, mods = ~ response20_clean$Duration_weeks)
mreg1


###meta-regression (illness duration)
library(metafor)
library(ggplot2)  

response20_clean$dur_ill <- as.numeric(as.character(response20_clean$`dur_ill`))
mreg1 <- rma.glmm(measure="PLO", xi=response20_clean$e1, ni=response20_clean$n1, mods = ~ response20_clean$dur_ill)
mreg1


png("reg_plot_rr20illdur.png", width = 16, height = 12, units = "in", res = 300)

# Set up plot area with clean aesthetics
par(mar = c(5, 5, 4, 2) + 0.1, 
    mgp = c(3, 1, 0), 
    cex.lab = 1.5, 
    cex.axis = 1.2, 
    cex.main = 1.7)

# Generate predicted values
pred_data <- data.frame(
  dur_ill = seq(
    min(response20_clean$dur_ill, na.rm = TRUE),
    max(response20_clean$dur_ill, na.rm = TRUE),
    length.out = 100
  )
)
preds <- predict(mreg1, newmods = pred_data$dur_ill)

# Convert to probabilities
pred_data$pred_prob <- plogis(preds$pred)
pred_data$ci_lb <- plogis(preds$ci.lb)
pred_data$ci_ub <- plogis(preds$ci.ub)

# Create plot with black points
plot(
  x = response20_clean$dur_ill,
  y = response20_clean$e1 / response20_clean$n1,
  xlab = "Duration of Illness",
  ylab = "Response Rate",
  pch = 16,  # Solid black points
  col = "black",
  cex = 1.8,
  las = 1,
  bty = "l",
  xlim = range(pred_data$dur_ill),
  ylim = range(c(response20_clean$e1/response20_clean$n1, pred_data$ci_lb, pred_data$ci_ub), na.rm = TRUE)
)

# Add confidence interval first (grey)
polygon(
  x = c(pred_data$dur_ill, rev(pred_data$dur_ill)),
  y = c(pred_data$ci_lb, rev(pred_data$ci_ub)),
  col = "grey80",
  border = NA
)

# Add regression line (black) ON TOP of the CI
lines(pred_data$dur_ill, pred_data$pred_prob, 
      col = "black", 
      lwd = 3)

# Replot points to make sure they're visible
points(response20_clean$dur_ill,
       response20_clean$e1 / response20_clean$n1,
       pch = 16,
       col = "black",
       cex = 1.8)

# Add legend
legend("topright", 
       legend = c("Observed Proportions", "Predicted Probability (95% CI)"),
       pch = c(16, NA),
       lty = c(NA, 1),
       col = c("black", "black"),
       lwd = c(NA, 3),
       pt.cex = 1.5,
       cex = 1.2,
       bty = "n")



dev.off()




#3. Nonlinear Models (quadratic and spline)

# Quadratic model
mreg_quad <- rma.glmm(
  measure = "PLO",
  xi = e1,
  ni = n1,
  mods = ~ dur_ill + I(dur_ill^2),
  data = response20_clean
)

mreg_quad

# Compare model fits using AIC, BIC, and log-likelihood
model_comparison <- data.frame(
  Model = c("Linear (mreg1)", "Quadratic (mreg_quad)"),
  LogLik = c(logLik(mreg1), logLik(mreg_quad)),
  AIC = c(AIC(mreg1), AIC(mreg_quad)),
  BIC = c(BIC(mreg1), BIC(mreg_quad))
)

# Print model comparison
print(model_comparison)

# Check significance of the quadratic term in mreg_quad
summary(mreg_quad)

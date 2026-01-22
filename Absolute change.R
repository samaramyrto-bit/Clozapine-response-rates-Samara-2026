#load libraries
library(readxl)
library(meta)

#import data
sheet_name1 <- "Abs"
response1 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet=sheet_name1) # put your path
View(response1)

######### outcome 1: absolute changes in schizophrenia symptoms #########

response1$mean <- as.numeric(as.character(response1$abs))
response1$sd <- as.numeric(as.character(response1$SD))
response1$n2 <- as.numeric(as.character(response1$n))

# Remove rows where conversion resulted in NA
response1_abs <- response1[!is.na(response1$mean) & !is.na(response1$sd) & !is.na(response1$n2),]

# Round and convert to integers explicitly
response1_abs$mean <- as.integer(round(response1_abs$mean))
response1_abs$sd <- as.integer(round(response1_abs$sd))
response1_abs$n2 <- as.integer(round(response1_abs$n2))  

# metamean
abs_outc <- metamean(n=response1_abs$n2,
                     mean=response1_abs$mean,
                     sd=response1_abs$sd,
                     studlab = response1_abs$study,
                     sm = "MRAW",
                     random = TRUE,
                     data = response1_abs)

summary (abs_outc)

#### TRS vs NON TRS

sheet_name1 <- "Abs"
response1 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet=sheet_name1) # put your path
View(response1)

response1$mean <- as.numeric(as.character(response1$abs))
response1$sd <- as.numeric(as.character(response1$SD))
response1$n2 <- as.numeric(as.character(response1$n))

# Remove rows where conversion resulted in NA
response1_abs <- response1[!is.na(response1$mean) & !is.na(response1$sd) & !is.na(response1$n2),]

# Round and convert to integers explicitly
response1_abs$mean <- as.integer(round(response1_abs$mean))
response1_abs$sd <- as.integer(round(response1_abs$sd))
response1_abs$n2 <- as.integer(round(response1_abs$n2))  

response1_abs$TRS1 <- factor(response1_abs$TRS1 ,levels=0:1, labels=c("Chronic patients; non Treatment-Resistant Schizophrenia","Treatment-Resistant Scizophrenia" ))

abs_outcTRS1 <- metamean(n=response1_abs$n2,
                         mean=response1_abs$mean,
                         sd=response1_abs$sd,
                         studlab = response1_abs$study,
                         sm = "MRAW",
                         random = TRUE,
                         data = response1_abs, subgroup = TRS1)

summary (abs_outcTRS1)

png("forest_plot_Abs_subTRS.png", width = 20, height = 15, units = "in", res = 300)  # High-res (300 DPI)

forest( abs_outcTRS1,
        xlab = "Mean Value (95% CI)",  # X-axis label
        leftcols = c("studlab", "mean", "n"),  # Columns on left
        rightcols = c("effect", "ci"),  # Columns on right
        col.square = "blue",  # Color of squares
        col.diamond = "red",  # Color of diamond
        print.I2 = TRUE,      # Show I² heterogeneity
        print.tau2 = TRUE, )    # Show tau²

dev.off()  # Saves the plot

####subgroup (TRS4 4 groups)

sheet_name1 <- "Abs"
response1 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet=sheet_name1) # put your path
View(response1)


response1$mean <- as.numeric(as.character(response1$abs))
response1$sd <- as.numeric(as.character(response1$SD))
response1$n2 <- as.numeric(as.character(response1$n))

# Remove rows where conversion resulted in NA
response1_abs <- response1[!is.na(response1$mean) & !is.na(response1$sd) & !is.na(response1$n2),]

# Round and convert to integers explicitly
response1_abs$mean <- as.integer(round(response1_abs$mean))
response1_abs$sd <- as.integer(round(response1_abs$sd))
response1_abs$n2 <- as.integer(round(response1_abs$n2))  



response1_abs$TRS4 <- factor(response1_abs$TRS4 ,levels=-1:3, labels=c("First-episode Schizophrenia", "Chronic patients; non Treatment-Resistant Schizophrenia"
                                                                       ,"One failed prior antipsychotic trial", "Two failed prior antipsychotict trials", "Ultra-treatment-resistant Schizophrenia" ))

abs_outcTRS2 <- metamean(n=response1_abs$n2,
                         mean=response1_abs$mean,
                         sd=response1_abs$sd,
                         studlab = response1_abs$study,
                         sm = "MRAW",
                         random = TRUE,
                         data = response1_abs, subgroup = TRS4)

summary (abs_outcTRS2)

png("forest_plot_Abs_subTRS4.png", width = 24, height = 18, units = "in", res = 300)  # High-res (300 DPI)

forest( abs_outcTRS2,
        xlab = "Mean Value (95% CI)",  # X-axis label
        leftcols = c("studlab", "n"),  # Columns on left
        rightcols = c("effect", "ci"),  # Columns on right
        col.square = "blue",  # Color of squares
        col.diamond = "red",  # Color of diamond
        print.I2 = TRUE,      # Show I² heterogeneity
        print.tau2 = TRUE, )    # Show tau²

dev.off()  # Saves the plot

#####subgroup Age groups

sheet_name1 <- "Abs"
response1 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet=sheet_name1) # put your path
View(response1)


response1$mean <- as.numeric(as.character(response1$abs))
response1$sd <- as.numeric(as.character(response1$SD))
response1$n2 <- as.numeric(as.character(response1$n))

# Remove rows where conversion resulted in NA
response1_abs <- response1[!is.na(response1$mean) & !is.na(response1$sd) & !is.na(response1$n2),]

# Round and convert to integers explicitly
response1_abs$mean <- as.integer(round(response1_abs$mean))
response1_abs$sd <- as.integer(round(response1_abs$sd))
response1_abs$n2 <- as.integer(round(response1_abs$n2))  



response1_abs$AgeGroup <- factor(response1_abs$AgeGroup ,levels=0:2, labels=c("Adult patients", "Children and adolescents"
                                                                              ,"Elderly patients" ))

abs_outc3 <- metamean(n=response1_abs$n2,
                      mean=response1_abs$mean,
                      sd=response1_abs$sd,
                      studlab = response1_abs$study,
                      sm = "MRAW",
                      random = TRUE,
                      data = response1_abs, subgroup = AgeGroup)

summary (abs_outc3)

png("forest_plot_Abs_AgeGroup.png", width = 24, height = 18, units = "in", res = 300)  # High-res (300 DPI)

forest( abs_outc3,
        xlab = "Mean Value (95% CI)",  # X-axis label
        leftcols = c("studlab", "n"),  # Columns on left
        rightcols = c("effect", "ci"),  # Columns on right
        col.square = "blue",  # Color of squares
        col.diamond = "red",  # Color of diamond
        print.I2 = TRUE,      # Show I² heterogeneity
        print.tau2 = TRUE, )    # Show tau²

dev.off()  # Saves the plot

### short vs long

sheet_name1 <- "Abs"
response1 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet=sheet_name1) # put your path
View(response1)


response1$mean <- as.numeric(as.character(response1$abs))
response1$sd <- as.numeric(as.character(response1$SD))
response1$n2 <- as.numeric(as.character(response1$n))

# Remove rows where conversion resulted in NA
response1_abs <- response1[!is.na(response1$mean) & !is.na(response1$sd) & !is.na(response1$n2),]

# Round and convert to integers explicitly
response1_abs$mean <- as.integer(round(response1_abs$mean))
response1_abs$sd <- as.integer(round(response1_abs$sd))
response1_abs$n2 <- as.integer(round(response1_abs$n2))  



response1_abs$short <- factor(response1_abs$short ,levels=1:2, labels=c("Short-term data", "Long-term data" ))

abs_outc3 <- metamean(n=response1_abs$n2,
                      mean=response1_abs$mean,
                      sd=response1_abs$sd,
                      studlab = response1_abs$study,
                      sm = "MRAW",
                      random = TRUE,
                      data = response1_abs, subgroup = short)

summary (abs_outc3)

png("forest_plot_Abs_shortlong.png", width = 24, height = 18, units = "in", res = 300)  # High-res (300 DPI)

forest( abs_outc3,
        xlab = "Mean Value (95% CI)",  # X-axis label
        leftcols = c("studlab", "n"),  # Columns on left
        rightcols = c("effect", "ci"),  # Columns on right
        col.square = "blue",  # Color of squares
        col.diamond = "red",  # Color of diamond
        print.I2 = TRUE,      # Show I² heterogeneity
        print.tau2 = TRUE, )    # Show tau²

dev.off()  # Saves the plot


###sensitivity subset=(ITT==1)

response1_abs$TRS1 <- factor(response1_abs$TRS1 ,levels=0:1, labels=c("Chronic patients; non Treatment-Resistant Schizophrenia","Treatment-Resistant Scizophrenia" ))


abs_outc3 <- metamean(n=response1_abs$n2,
                      mean=response1_abs$mean,
                      sd=response1_abs$sd,
                      studlab = response1_abs$study,
                      sm = "MRAW",
                      random = TRUE,
                      data = response1_abs, subgroup = TRS1, subset=(ITT==1))

summary (abs_outc3)

png("forest_plot_Abs_ITTonly.png", width = 24, height = 18, units = "in", res = 300)  # High-res (300 DPI)

forest( abs_outc3,
        xlab = "Mean Value (95% CI)",  # X-axis label
        leftcols = c("studlab", "n"),  # Columns on left
        rightcols = c("effect", "ci"),  # Columns on right
        col.square = "blue",  # Color of squares
        col.diamond = "red",  # Color of diamond
        print.I2 = TRUE,      # Show I² heterogeneity
        print.tau2 = TRUE, )    # Show tau²

dev.off()


### META-REGRESSIONS
### meta-regression absolute Publ Year
library(metafor)
response1$publication_year <- as.numeric(as.character(response1$`publication_year`))
# Meta-regression: Absolute change ~ Publication year
response1_abs$se_change <- response1_abs$SD / sqrt(response1_abs$n2)

mreg <- rma(
  yi = response1_abs$mean,       # Absolute change values
  sei = response1_abs$se_change,        # Standard errors
  mods = response1_abs$publication_year,  # Moderator: year
  data = response1_abs,
  method = "REML"         # Recommended for meta-regression
)
mreg

png("mreg_Abs_pubyear.png", width = 24, height = 18, units = "in", res = 300)  # High-res (300 DPI)

regplot(mreg, xlab = "Publication Year", ylab = "Absolute Change")

dev.off()

### meta-regression absolute Dur Illnes

library(metafor)
response1$dur_ill <- as.numeric(as.character(response1$`dur_ill`))

# Remove rows where conversion resulted in NA
response1_abs <- response1[!is.na(response1$mean) & !is.na(response1$sd) & !is.na(response1$n2)& !is.na(response1$dur_ill),]


response1_abs$se_change <- response1_abs$SD / sqrt(response1_abs$n2)

mreg <- rma(
  yi = response1_abs$mean,       # Absolute change values
  sei = response1_abs$se_change,        # Standard errors
  mods = response1_abs$dur_ill,  # Moderator: year
  data = response1_abs,
  method = "REML"         # Recommended for meta-regression
)
mreg

png("regplot_abs_durill.png", width = 15, height = 12, units = "in", res = 300)  # High-res (300 DPI)

regplot(mreg, xlab = "Duration of illness", ylab = "Absolute Change")

dev.off()

### Regr Age
library(metafor)
response1$age <- as.numeric(as.character(response1$`age`))


response1_abs <- response1[!is.na(response1$mean) & !is.na(response1$sd) & !is.na(response1$n2)& !is.na(response1$age),]


response1_abs$se_change <- response1_abs$SD / sqrt(response1_abs$n2)

mreg <- rma(
  yi = response1_abs$mean,       # Absolute change values
  sei = response1_abs$se_change,        # Standard errors
  mods = response1_abs$age,  # Moderator: year
  data = response1_abs,
  method = "REML"         # Recommended for meta-regression
)
mreg

png("regplot_abs_age.png", width = 15, height = 12, units = "in", res = 300)  # High-res (300 DPI)

regplot(mreg, xlab = "Age", ylab = "Absolute Change")

dev.off()


#TOGETHER AGE AND DUR OF ILLNESS
# Ensure variables are numeric and handle missing values
response1_abs$age <- as.numeric(as.character(response1_abs$age))
response1_abs$dur_ill <- as.numeric(as.character(response1_abs$dur_ill))
response1_abs <- na.omit(response1_abs[, c("mean", "se_change", "age", "dur_ill")])

# Run multivariable meta-regression
mreg <- rma(
  yi = mean,                     # Outcome: absolute change
  sei = se_change,               # Standard error
  mods = ~ age + dur_ill,        # Moderators: age AND illness duration
  data = response1_abs,          # Data
  method = "REML"                # Estimation method
)

# View results
summary(mreg)

### Abs regr duration of trial
library(metafor)
response1$trial_dur <- as.numeric(as.character(response1$`trial_dur`))


response1_abs <- response1[!is.na(response1$mean) & !is.na(response1$sd) & !is.na(response1$n2)& !is.na(response1$trial_dur),]


response1_abs$se_change <- response1_abs$SD / sqrt(response1_abs$n2)

mreg <- rma(
  yi = response1_abs$mean,       # Absolute change values
  sei = response1_abs$se_change,        # Standard errors
  mods = response1_abs$trial_dur,  # Moderator: year
  data = response1_abs,
  method = "REML"         # Recommended for meta-regression
)
mreg

png("regplot_abs_trial_dur.png", width = 15, height = 12, units = "in", res = 300)  # High-res (300 DPI)

regplot(mreg, xlab = "Trial duration in weeks", ylab = "Absolute Change")

dev.off()

### Abs regr panss baseline not done due to mathematical coupling

### Abs regr Trial Duration
library(metafor)
response1$trial_dur <- as.numeric(as.character(response1$`trial_dur`))


response1_abs <- response1[!is.na(response1$mean) & !is.na(response1$sd) & !is.na(response1$n2)& !is.na(response1$trial_dur),]


response1_abs$se_change <- response1_abs$SD / sqrt(response1_abs$n2)

mreg <- rma(
  yi = response1_abs$mean,       # Absolute change values
  sei = response1_abs$se_change,        # Standard errors
  mods = response1_abs$trial_dur,  # Moderator: trial dur
  data = response1_abs,
  method = "REML"         # Recommended for meta-regression
)
mreg

png("regplot_abs_trialdur.png", width = 15, height = 12, units = "in", res = 300)  # High-res (300 DPI)

regplot(mreg, xlab = "Trial duration in weeks", ylab = "Absolute Change")

dev.off()


### Abs regr Dose
library(metafor)
response1$dose <- as.numeric(as.character(response1$`dose`))


response1_abs <- response1[!is.na(response1$mean) & !is.na(response1$sd) & !is.na(response1$n2)& !is.na(response1$dose),]


response1_abs$se_change <- response1_abs$SD / sqrt(response1_abs$n2)

mreg <- rma(
  yi = response1_abs$mean,       # Absolute change values
  sei = response1_abs$se_change,        # Standard errors
  mods = response1_abs$dose,  # Moderator: dose
  data = response1_abs,
  method = "REML"         # Recommended for meta-regression
)
mreg

png("regplot_abs_dose.png", width = 15, height = 12, units = "in", res = 300)  # High-res (300 DPI)

regplot(mreg, xlab = "Clozapine dose", ylab = "Absolute Change")

dev.off()

### Abs regr perc males
library(metafor)
response1$perc_males <- as.numeric(as.character(response1$`perc_males`))


response1_abs <- response1[!is.na(response1$mean) & !is.na(response1$sd) & !is.na(response1$n2)& !is.na(response1$perc_males),]


response1_abs$se_change <- response1_abs$SD / sqrt(response1_abs$n2)

mreg <- rma(
  yi = response1_abs$mean,       # Absolute change values
  sei = response1_abs$se_change,        # Standard errors
  mods = response1_abs$perc_males,  # Moderator: dose
  data = response1_abs,
  method = "REML"         # Recommended for meta-regression
)
mreg

png("regplot_abs_males.png", width = 15, height = 12, units = "in", res = 300)  # High-res (300 DPI)

regplot(mreg, xlab = "Perc.males", ylab = "Absolute Change")

dev.off()


##multivariable dur_ill + dose
response1_abs$dur_ill <- as.numeric(response1_abs$dur_ill)
response1_abs$dose <- as.numeric(response1_abs$dose)
response1_abs$age <- as.numeric(response1_abs$age)

mreg <- rma(
  yi = mean,                     # Outcome: absolute change
  sei = se_change,               # Standard error
  mods = ~ dur_ill + dose ,        # Moderators: dur ill AND dose
  data = response1_abs,          # Data
  method = "REML"                # Estimation method
)

# View results
summary(mreg)

###check if dur illness is non linear
rma(yi = mean, sei = se_change, mods = ~ dur_ill + I(dur_ill^2) + dose, data = response1_abs)

###Non linear dur illness
sheet_name1 <- "Abs"
response1 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet=sheet_name1) # put your path
View(response1)

######### outcome   #########


# 1. First check and clean your data
library(metafor)

# 1. Clean and prepare data (as before)
response1$dur_ill <- as.numeric(as.character(response1$dur_ill))
response1_abs <- response1[!is.na(response1$abs) & !is.na(response1$SD) & !is.na(response1$n) & !is.na(response1$dur_ill), ]
response1_abs$se_change <- response1_abs$SD / sqrt(response1_abs$n)  # Ensure 'sd' is correct (not 'SD')

# 2. Fit the nonlinear (quadratic) meta-regression
mreg_nonlinear <- rma(
  yi = abs,                      
  sei = se_change,                
  mods = ~ dur_ill + I(dur_ill^2),  # Linear + quadratic terms
  data = response1_abs,
  method = "REML"                  
)

# View results
summary(mreg_nonlinear)

# 3. Create plot with explicit limits
png("regplot_abs_durill_nonlinear.png", width = 15, height = 12, units = "in", res = 300)

# Use regplot to visualize the meta-regression curve
regplot(
  mreg_nonlinear,
  mod = "dur_ill",          # Specify the moderator to plot
  xlab = "Duration of Illness (years)",
  ylab = "Absolute Change in PANSS score",
  pch = 19,
  xlim = range(response1_abs$dur_ill, na.rm = TRUE),
  ylim = range(response1_abs$abs, na.rm = TRUE)
)

# Add reference line at no change (if relevant)
abline(h = 0, lty = 2, col = "gray")

dev.off()

# Linear model
mreg_linear <- rma(yi = abs, sei = se_change, mods = ~ dur_ill, data = response1_abs)
summary(mreg_linear)

# Compare AIC/BIC
AIC(mreg_linear, mreg_nonlinear)
BIC(mreg_linear, mreg_nonlinear)


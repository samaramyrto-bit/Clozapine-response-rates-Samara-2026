#### percentage change

sheet_name2 <- "percSD"
response2 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet=sheet_name2) # put your path
View(response2)

#calculate SD
calculate_percent_change_sd <- function(
    pre_mean, pre_sd,       # Baseline mean and SD
    change_mean, change_sd,  # Change from baseline mean and SD
    rho = 0.5                # Assumed correlation (default 0.5)
) {
  ratio <- change_mean / pre_mean
  
  variance <- ratio^2 * (
    (change_sd^2 / change_mean^2) + 
      (pre_sd^2 / pre_mean^2) - 
      (2 * rho * change_sd * pre_sd) / (change_mean * pre_mean)
  )
  
  sd_percent <- sqrt(variance) * 100  # Convert to percentage
  
  return(sd_percent)
}

response2$sd_percent <- mapply(
  calculate_percent_change_sd,
  response2$pre_mean,
  response2$pre_sd,
  response2$change_mean,
  response2$change_sd,
  MoreArgs = list(rho = 0.5)  # Shared correlation
)

# View results
print(response2[, c("study", "sd_percent")])

#### SDs calculated and for the remaining studies imputed


library(meta)
sheet_name2 <- "Perc"
response2 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet=sheet_name2) # put your path
View(response2)

response2$TRS1 <- factor(response2$TRS1 ,levels=0:1, labels=c("Chronic patients; non Treatment-Resistant Schizophrenia","Treatment-Resistant Scizophrenia" ))


# Meta-analysis of percentage changes (raw means)
perc_outc <- metamean(
  n = n,
  mean = perc,  # Percentage values (e.g., 10 for 10%)
  sd = sd,             # Estimated SD
  studlab = study,
  sm = "MRAW",              # Raw mean (for percentages)
  method.tau = "REML",      # Random-effects
  data = response2, subgroup =TRS1
)

summary(perc_outc)


png("forest_plot_percTRS1.png", width = 24, height = 18, units = "in", res = 300)  # High-res (300 DPI)

forest(perc_outc, 
       xlab = "Mean Value (95% CI)",  # X-axis label
       leftcols = c("study", "perc", "n"),  # Columns on left
       rightcols = c("effect", "ci"),  # Columns on right
       col.square = "blue",  # Color of squares
       col.diamond = "red",  # Color of diamond
       print.I2 = TRUE,      # Show I² heterogeneity
       print.tau2 = TRUE)    # Show tau²

dev.off()  # Saves the plot


# 2. Subgroup analysis TRS4

library(meta)
sheet_name2 <- "Perc"
response2 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet=sheet_name2) # put your path
View(response2)


response2$TRS4 <- factor(response2$TRS4 ,levels=-1:3, labels=c("First-episode Schizophrenia", "Chronic patients; non Treatment-Resistant Schizophrenia"
                                                               ,"One failed prior antipsychotic trial", "Two failed prior antipsychotict trials", "Ultra-treatment-resistant Schizophrenia" ))

perc_outc <- metamean(
  n = n,
  mean = perc,  # Percentage values (e.g., 10 for 10%)
  sd = sd,             # Estimated SD
  studlab = study,
  sm = "MRAW",              # Raw mean (for percentages)
  method.tau = "REML",      # Random-effects
  data = response2, subgroup = TRS4)  


summary(perc_outc)

png("forest_plot_percTRS4.png", width = 24, height = 18, units = "in", res = 300)  # High-res (300 DPI)

forest(perc_outc, 
       xlab = "Mean Value (95% CI)",  # X-axis label
       leftcols = c("study", "perc", "n"),  # Columns on left
       rightcols = c("effect", "ci"),  # Columns on right
       col.square = "blue",  # Color of squares
       col.diamond = "red",  # Color of diamond
       print.I2 = TRUE,      # Show I² heterogeneity
       print.tau2 = TRUE)    # Show tau²

dev.off()  # Saves the plot

###Subgroup analysis age group
sheet_name2 <- "Perc"
response2 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet=sheet_name2) # put your path
View(response2)

response2$AgeGroup <- factor(response2$AgeGroup ,levels=0:2, labels=c("Adult patients", "Children and adolescents"
                                                                      ,"Elderly patients" ))

perc_outc <- metamean(
  n = n,
  mean = perc,  # Percentage values (e.g., 10 for 10%)
  sd = sd,             # Estimated SD
  studlab = study,
  sm = "MRAW",              # Raw mean (for percentages)
  method.tau = "REML",      # Random-effects
  data = response2, subgroup = AgeGroup)                              

summary(perc_outc)

png("forest_plot_percAgeGroup.png", width = 24, height = 18, units = "in", res = 300)  # High-res (300 DPI)

forest(perc_outc, 
       xlab = "Mean Value (95% CI)",  # X-axis label
       leftcols = c("study", "perc", "n"),  # Columns on left
       rightcols = c("effect", "ci"),  # Columns on right
       col.square = "blue",  # Color of squares
       col.diamond = "red",  # Color of diamond
       print.I2 = TRUE,      # Show I² heterogeneity
       print.tau2 = TRUE)    # Show tau²

dev.off()  # Saves the plot

####short long
sheet_name2 <- "Perc"
response2 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet=sheet_name2) # put your path
View(response2)


response2$short <- factor(response2$short ,levels=1:2, labels=c("Short-term data"
                                                                ,"Long-term data" ))

perc_outc <- metamean(
  n = n,
  mean = perc,  # Percentage values (e.g., 10 for 10%)
  sd = sd,             # Estimated SD
  studlab = study,
  sm = "MRAW",              # Raw mean (for percentages)
  method.tau = "REML",      # Random-effects
  data = response2, subgroup = short)                              

summary(perc_outc)

png("forest_plot_percShortLong.png", width = 24, height = 18, units = "in", res = 300)  # High-res (300 DPI)

forest(perc_outc, 
       xlab = "Mean Value (95% CI)",  # X-axis label
       leftcols = c("study", "perc", "n"),  # Columns on left
       rightcols = c("effect", "ci"),  # Columns on right
       col.square = "blue",  # Color of squares
       col.diamond = "red",  # Color of diamond
       print.I2 = TRUE,      # Show I² heterogeneity
       print.tau2 = TRUE)    # Show tau²

dev.off()  # Saves the plot


###strict ITT only
sheet_name2 <- "Perc"
response2 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet=sheet_name2) # put your path
View(response2)

response2$TRS1 <- factor(response2$TRS1 ,levels=0:1, labels=c("Chronic patients; non Treatment-Resistant Schizophrenia","Treatment-Resistant Scizophrenia" ))


# Meta-analysis of percentage changes (raw means)
perc_outc <- metamean(
  n = nrand,
  mean = perc,  # Percentage values (e.g., 10 for 10%)
  sd = sd,             # Estimated SD
  studlab = study,
  sm = "MRAW",              # Raw mean (for percentages)
  method.tau = "REML",      # Random-effects
  data = response2, subgroup = TRS1, subset=(ITT==1)
)

summary(perc_outc)


png("forest_plot_percITT.png", width = 24, height = 18, units = "in", res = 300)  # High-res (300 DPI)

forest(perc_outc, 
       xlab = "Mean Value (95% CI)",  # X-axis label
       leftcols = c("study", "perc", "nrand"),  # Columns on left
       rightcols = c("effect", "ci"),  # Columns on right
       col.square = "blue",  # Color of squares
       col.diamond = "red",  # Color of diamond
       print.I2 = TRUE,      # Show I² heterogeneity
       print.tau2 = TRUE)    # Show tau²

dev.off()  # Saves the plot


###METAREGRESSIONS

###metareg perc males
# Load data
sheet_name2 <- "Perc"
response2 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet = sheet_name2)
View(response2)


library(metafor)     

#perc_males

# Clean data: Remove NA values and ensure numeric type
response2 <- response2[!is.na(response2$perc) & !is.na(response2$perc_males), ]
response2$perc_males <- as.numeric(as.character(response2$perc_males))


# Check for non-finite values 
if (any(!is.finite(response2$perc_males))) {
  warning("Non-finite values in males. Removing them.")
  response2 <- response2[is.finite(response2$perc_males), ]
}

# Meta-regression
mreg_perc <- rma(
  yi = perc,  
  sei = sd / sqrt(n),  # Calculate SE from SD and sample size
  mods = ~ perc_males,  
  data = response2,
  method = "REML"
)

summary(mreg_perc)

###trial duration
# Load data
sheet_name2 <- "Perc"
response2 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet = sheet_name2)
View(response2)


# Clean data: Remove NA values and ensure numeric type
response2 <- response2[!is.na(response2$perc) & !is.na(response2$trial_dur), ]
response2$trial_dur <- as.numeric(as.character(response2$trial_dur))


# Check for non-finite values 
if (any(!is.finite(response2$trial_dur))) {
  warning("Non-finite values in males. Removing them.")
  response2 <- response2[is.finite(response2$trial_dur), ]
}

# Meta-regression
mreg_perc <- rma(
  yi = perc,  
  sei = sd / sqrt(n),  # Calculate SE from SD and sample size
  mods = ~ trial_dur,  
  data = response2,
  method = "REML"
)

summary(mreg_perc)

###publication year
# Load data
sheet_name2 <- "Perc"
response2 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet = sheet_name2)
View(response2)


# Clean data: Remove NA values and ensure numeric type
response2 <- response2[!is.na(response2$perc) & !is.na(response2$publication_year), ]
response2$publication_year <- as.numeric(as.character(response2$publication_year))


# Check for non-finite values 
if (any(!is.finite(response2$publication_year))) {
  warning("Non-finite values in males. Removing them.")
  response2 <- response2[is.finite(response2$publication_year), ]
}

# Meta-regression
mreg_perc <- rma(
  yi = perc,  
  sei = sd / sqrt(n),  # Calculate SE from SD and sample size
  mods = ~ publication_year,  
  data = response2,
  method = "REML"
)

summary(mreg_perc)


###metaregr dose
# Load data
sheet_name2 <- "Perc"
response2 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet = sheet_name2)
View(response2)


# Clean data: Remove NA values and ensure numeric type
response2 <- response2[!is.na(response2$perc) & !is.na(response2$dose), ]
response2$dose <- as.numeric(as.character(response2$dose))


# Check for non-finite values 
if (any(!is.finite(response2$dose))) {
  warning("Non-finite values . Removing them.")
  response2 <- response2[is.finite(response2$dose), ]
}

# Meta-regression
mreg_perc <- rma(
  yi = perc,  
  sei = sd / sqrt(n),  # Calculate SE from SD and sample size
  mods = ~ dose,  
  data = response2,
  method = "REML"
)

summary(mreg_perc)

####dose+dur ill
sheet_name2 <- "Perc"
response2 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet = sheet_name2)
View(response2)


# Clean data: Remove NA values and ensure numeric type
response2 <- response2[!is.na(response2$perc) & !is.na(response2$dose), ]
response2$dose <- as.numeric(as.character(response2$dose))


# Check for non-finite values 
if (any(!is.finite(response2$dose))) {
  warning("Non-finite values . Removing them.")
  response2 <- response2[is.finite(response2$dose), ]
}


# Clean data: Remove NA values and ensure numeric type
response2 <- response2[!is.na(response2$perc) & !is.na(response2$dur_ill), ]
response2$dur_ill <- as.numeric(as.character(response2$dur_ill))


# Check for non-finite values in dur_ill
if (any(!is.finite(response2$dur_ill))) {
  warning("Non-finite values in dur_ill. Removing them.")
  response2 <- response2[is.finite(response2$dur_ill), ]
}

mreg_perc <- rma(
  yi = perc,  
  sei = sd / sqrt(n),  # SE from SD and sample size
  mods = ~ dose + dur_ill,  # Two predictors
  data = response2,
  method = "REML"
)

summary(mreg_perc)

###metareg AGE
# Load data
sheet_name2 <- "Perc"
response2 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet = sheet_name2)
View(response2)


# Clean data: Remove NA values and ensure numeric type
response2 <- response2[!is.na(response2$perc) & !is.na(response2$age), ]
response2$age <- as.numeric(as.character(response2$age))


# Check for non-finite values in age
if (any(!is.finite(response2$age))) {
  warning("Non-finite values in age. Removing them.")
  response2 <- response2[is.finite(response2$age), ]
}

# Meta-regression
mreg_perc <- rma(
  yi = perc,  
  sei = sd / sqrt(n),  # Calculate SE from SD and sample size
  mods = ~ age,  
  data = response2,
  method = "REML"
)

summary(mreg_perc)


####age+dur ill
sheet_name2 <- "Perc"
response2 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet = sheet_name2)
View(response2)


# Clean data: Remove NA values and ensure numeric type
response2 <- response2[!is.na(response2$perc) & !is.na(response2$age), ]
response2$age <- as.numeric(as.character(response2$age))


# Check for non-finite values 
if (any(!is.finite(response2$age))) {
  warning("Non-finite values . Removing them.")
  response2 <- response2[is.finite(response2$age), ]
}


# Clean data: Remove NA values and ensure numeric type
response2 <- response2[!is.na(response2$perc) & !is.na(response2$dur_ill), ]
response2$dur_ill <- as.numeric(as.character(response2$dur_ill))


# Check for non-finite values in dur_ill
if (any(!is.finite(response2$dur_ill))) {
  warning("Non-finite values in dur_ill. Removing them.")
  response2 <- response2[is.finite(response2$dur_ill), ]
}




mreg_perc <- rma(
  yi = perc,  
  sei = sd / sqrt(n),  # SE from SD and sample size
  mods = ~ age + dur_ill,  # Two predictors
  data = response2,
  method = "REML"
)

summary(mreg_perc)

mreg_perc <- rma(
  yi = perc,  
  sei = sd / sqrt(n),  # SE from SD and sample size
  mods = ~ age + dur_ill+dose,  # Two predictors
  data = response2,
  method = "REML"
)

summary(mreg_perc)

library(ggplot2)

# First create and store the plot
journal_plot <- ggplot(response2, aes(x = dur_ill, y = perc)) + 
  geom_point(aes(size = age, color = age), alpha = 0.8) +
  scale_color_viridis_c(name = "Patient Age") +
  geom_smooth(method = "lm", color = "#2E86AB") +
  labs(x = "Duration of Illness (years)", y = "Percentage Change") +
  theme_classic()

# Then save it - ensure this runs immediately after plot creation
ggsave("age_durill.tiff",
       plot = journal_plot,
       width = 8.5,
       height = 6,
       units = "in",
       dpi = 600,
       compression = "lzw",
       bg = "white")


###metareg duration of illness
# Load data
sheet_name2 <- "Perc"
response2 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet = sheet_name2)



# Clean data: Remove NA values and ensure numeric type
response2 <- response2[!is.na(response2$perc) & !is.na(response2$dur_ill), ]
response2$dur_ill <- as.numeric(as.character(response2$dur_ill))


# Check for non-finite values in dur_ill
if (any(!is.finite(response2$dur_ill))) {
  warning("Non-finite values in dur_ill. Removing them.")
  response2 <- response2[is.finite(response2$dur_ill), ]
}

# Meta-regression
mreg_perc <- rma(
  yi = perc,  
  sei = sd / sqrt(n),  # Calculate SE from SD and sample size
  mods = ~ dur_ill,  
  data = response2,
  method = "REML"
)

summary(mreg_perc)

# Plotting with safety checks
png("mr_pc_durill.png", width = 10, height = 8, units = "in", res = 300)

# Ensure xlim/ylim values are finite
xlim_range <- range(response2$dur_ill, na.rm = TRUE)
ylim_range <- c(-50, 100)  # Adjust as needed

regplot(
  mreg_perc,
  xlab = "Duration of illness",
  ylab = "Percentage Change from Baseline",
  psize = 2 / (response2$sd / sqrt(response2$n)),  # Convert SD to SE, then inverse
  pch = 21,
  bg = "blue",
  col = "black",
  las = 1,
  xlim = xlim_range,  # Use computed finite range
  ylim = ylim_range
)

abline(h = 0, lty = 2, col = "gray")
dev.off()

###check nonlinear
mreg_perc_nonlinear <- rma(
  yi = perc,  
  sei = sd / sqrt(n),  # SE from SD and sample size
  mods = ~ dur_ill + I(dur_ill^2),  # Linear + Quadratic term
  data = response2,
  method = "REML"
)

summary(mreg_perc_nonlinear)

anova(mreg_perc, mreg_perc_nonlinear) #compare both models

# Refit with ML
mreg_perc_ML <- rma(
  yi = perc, sei = sd / sqrt(n), 
  mods = ~ dur_ill, data = response2, method = "ML"
)

mreg_perc_nonlinear_ML <- rma(
  yi = perc, sei = sd / sqrt(n), 
  mods = ~ dur_ill + I(dur_ill^2), data = response2, method = "ML"
)

# Re-run ANOVA
anova(mreg_perc_ML, mreg_perc_nonlinear_ML)

png("mr_pc_nonlineardurill.png", width = 10, height = 8, units = "in", res = 300)

# Calculate safe plotting ranges
xlim_range <- range(response2$dur_ill, na.rm = TRUE, finite = TRUE)
ylim_range <- range(response2$perc, na.rm = TRUE, finite = TRUE) + c(-10, 10)  # Add padding

# Create a dummy variable for plotting
plot_data <- data.frame(dur_ill = seq(xlim_range[1], xlim_range[2], length.out = 100))

tryCatch({
  regplot(
    mreg_perc_nonlinear,
    mod = "dur_ill",  # Explicitly specify which predictor to plot
    xvals = plot_data$dur_ill,  # Provide x-values for prediction
    xlab = "Duration of Illness (years)",
    ylab = "Percentage Change from Baseline (%)",
    psize = 2 / (response2$sd / sqrt(response2$n)),
    pch = 21,
    bg = ifelse(response2$perc > 0, "blue", "red"),
    col = "black",
    las = 1,
    xlim = xlim_range,
    ylim = ylim_range,
    pred = TRUE,
    ci = TRUE,
    main = "Quadratic Relationship: Illness Duration vs. Treatment Response"
  )
  
  abline(h = 0, lty = 2, col = "gray50")
  grid(nx = NULL, ny = NULL, lty = 3, col = "gray80")
  
}, error = function(e) {
  message("Plotting error: ", e$message)
  plot.new()
  text(0.5, 0.5, "Plotting Error", cex = 1.2, col = "red")
})

dev.off()


###publication
mreg_pcdate <- rma(
  yi = response2$perc,  
  sei = sd / sqrt(n),
  mods = ~response2$publication_year,  # Use formula syntax here
  data = response2,
  method = "REML"
)

png("mr_pc_year.png", width = 10, height = 8, units = "in", res = 300)

regplot(
  mreg_pcdate,                        # Fitted meta-regression model
  xlab = "Publication year", # X-axis label
  ylab = "Percentage Change from Baseline", # Y-axis label
  psize = 2/sqrt(response2$se_perc_pos), # Bubble size = inverse SE (larger = more precise)
  pch = 21,                          # Filled circles
  bg = "blue",                       # Bubble color
  col = "black",                     # Border color
  las = 1,                           # Axis labels horizontal
  xlim = c(min(response2$publication_year), max(response2$publication_year)), # X-axis limits
  ylim = c(-50, 100)                 # Y-axis limits (adjust as needed)
)

# Add a reference line at y=0 (no change)
abline(h = 0, lty = 2, col = "gray")


dev.off()

#### non linear duration

# Load data and calculate SE (same as before)
sheet_name2 <- "Perc"
response2 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet = sheet_name2)
response2$se_perc <- response2$perc / sqrt(response2$n)
response2 <- response2[!is.na(response2$perc) & !is.na(response2$dur_ill), ]
response2$dur_ill <- as.numeric(as.character(response2$dur_ill))

# CRITICAL FIX: Verify finite values exist
if(all(!is.finite(response2$dur_ill))) {
  stop("No finite values in dur_ill - check data quality")
}

# Remove any remaining non-finite values
response2 <- response2[is.finite(response2$dur_ill), ]

# Add squared term
response2$dur_ill_sq <- response2$dur_ill^2

# Fit nonlinear model
mreg_perc_nl <- rma(
  yi = perc,  
  sei = se_perc,
  mods = ~ dur_ill + dur_ill_sq,
  data = response2,
  method = "REML"
)
mreg_perc_nl
# SAFE prediction sequence
dur_ill_range <- range(response2$dur_ill, na.rm = TRUE)
newdata <- data.frame(
  dur_ill = seq(dur_ill_range[1], dur_ill_range[2], length = 100)
)
newdata$dur_ill_sq <- newdata$dur_ill^2

# Generate plot
png("mr_pc_durill_nonlinear.png", width = 10, height = 8, units = "in", res = 300)

plot(response2$dur_ill, response2$perc,
     xlab = "Duration of illness (years)",
     ylab = "Percentage Change",
     pch = 21, bg = "blue", cex = 2/sqrt(response2$se_perc),
     ylim = c(-50, 100), las = 1)

# Only add curve if model converged
if(mreg_perc_nl$k > mreg_perc_nl$p) {
  pred <- predict(mreg_perc_nl, newmods = cbind(newdata$dur_ill, newdata$dur_ill_sq))
  lines(newdata$dur_ill, pred$pred, col = "red", lwd = 2)
  polygon(c(newdata$dur_ill, rev(newdata$dur_ill)),
          c(pred$ci.lb, rev(pred$ci.ub)),
          col = rgb(1,0,0,0.2), border = NA)
}

abline(h = 0, lty = 2, col = "gray")
dev.off()

sheet_name2 <- "Perc"
response2 <- read_excel("C://Users//mysad//Downloads//Response//perc_abs.xlsx", sheet = sheet_name2)
response2$se_perc <- response2$perc / sqrt(response2$n)
response2 <- response2[!is.na(response2$perc) & !is.na(response2$dur_ill), ]
response2$dur_ill <- as.numeric(as.character(response2$dur_ill))

# CRITICAL FIX: Verify finite values exist
if(all(!is.finite(response2$dur_ill))) {
  stop("No finite values in dur_ill - check data quality")
}

# Remove any remaining non-finite values
response2 <- response2[is.finite(response2$dur_ill), ]



# Fit the log-transformed model
response2$log_dur_ill <- log(response2$dur_ill + 1)

response2$se_perc <- abs(response2$se_perc)
mreg_perc_log <- rma(
  yi = perc,  
  sei = se_perc,
  mods = ~ log_dur_ill,
  data = response2,
  method = "REML"
)

weights(mreg_perc_log)

# Generate predictions for plotting
dur_ill_range <- range(response2$dur_ill, na.rm = TRUE)
newdata <- data.frame(
  dur_ill = seq(dur_ill_range[1], dur_ill_range[2], length = 100),
  log_dur_ill = log(seq(dur_ill_range[1], dur_ill_range[2], length = 100) + 1)
)
pred <- predict(mreg_perc_log, newmods = newdata$log_dur_ill)

# Generate and save the WEIGHTED plot
png("meta_regression_plot_weighted.png", width = 10, height = 8, units = "in", res = 300)

# Set up plot dimensions
par(mar = c(5, 6, 4, 2))  # Extra margin space for y-axis labels

# Get the correct random-effects weights from the model
response2$weight <- weights(mreg_perc_log)  # Use model weights, not 1/se_perc^2
weight_scaling <- 2 * (response2$weight / max(response2$weight))  # Scale to [0, 2]

# Create the plot with WEIGHTED point sizes
plot(response2$dur_ill, response2$perc,
     xlab = "Duration of illness (years)",
     ylab = "PANSS Percentage Change",
     pch = 21, 
     bg = adjustcolor("blue", alpha.f = 0.7),
     cex = weight_scaling,  # Scaled weights
     ylim = c(-100, 0),
     las = 1,
     yaxt = "n",
     main = "Meta-Regression of Treatment Response by Illness Duration\n(Point Size = Study Weight)")
# Add custom y-axis
axis(2, at = seq(-100, 0, by = 10), las = 1, cex.axis = 0.9)

# Add prediction line and CI band
lines(newdata$dur_ill, pred$pred, col = "red3", lwd = 3)
polygon(c(newdata$dur_ill, rev(newdata$dur_ill)),
        c(pred$ci.lb, rev(pred$ci.ub)),
        col = rgb(0.8, 0.2, 0.2, 0.3), border = NA)

# Add reference lines
abline(h = seq(-100, 0, by = 20), lty = 3, col = "gray80")
abline(h = 0, lty = 2, col = "black")

# Add study labels if available
if("study_id" %in% colnames(response2)) {
  text(response2$dur_ill, response2$perc, 
       labels = response2$study_id, 
       pos = 3, cex = 0.6, col = "gray40")
}

# Add legend (updated for weighted points)
legend("bottomright", 
       legend = c("Study estimates (size = weight)", "Predicted trend", "95% CI"),
       pch = c(21, NA, 15),
       pt.bg = c(adjustcolor("blue", 0.7), NA, NA),
       col = c("black", "red3", rgb(0.8, 0.2, 0.2, 0.4)),
       lty = c(NA, 1, NA),
       pt.cex = c(1.5, NA, 2),  # Legend uses fixed sizes
       bty = "n")

# Close the graphics device
dev.off()

summary(response2[, c("perc", "se_perc", "dur_ill")])
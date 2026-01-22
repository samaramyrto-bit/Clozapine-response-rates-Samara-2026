#load libraries
library(readxl)
library(meta)

#import data

library(readxl)
response20 <- read_excel("C://Users//mysad//Downloads//Response//response20.xlsx")
View(response20)

library(metafor)
response20_clean <- subset(response20, 
                           e1 >= 0 & n1 >= 0 & 
                             e1 %% 1 == 0 & n1 %% 1 == 0 & 
                             !is.na(e1) & !is.na(n1))

response20_clean$dur_ill <- as.numeric(as.character(response20_clean$`dur_ill`))

# Ensure e1 <= n1 (no impossible counts)
response20_clean <- subset(response20_clean, e1 <= n1)



# Create variables for piecewise regression
response20_clean$duration_pre10 <- pmin(response20_clean$dur_ill, 10)  # 0-10 years
response20_clean$duration_post10 <- pmax(response20_clean$dur_ill - 10, 0)  # Years beyond 10

# Fit piecewise meta-regression
mreg_piecewise <- rma.glmm(
  measure = "PLO",
  xi = e1,
  ni = n1,
  mods = ~ duration_pre10 + duration_post10,
  data = response20_clean
)

summary(mreg_piecewise)



##### plot, used in paper

library(ggplot2)

# Generate predictions
new_data <- data.frame(
  dur_ill = seq(0, max(response20_clean$dur_ill, na.rm = TRUE), length.out = 100)
)
new_data$pre10 <- pmin(new_data$dur_ill, 10)
new_data$post10 <- pmax(new_data$dur_ill - 10, 0)

mm <- model.matrix(~ pre10 + post10, new_data)
preds <- predict(mreg_piecewise, newmods = mm[, -1])

plot_data <- cbind(new_data, 
                   prob = plogis(preds$pred),
                   ci_lb = plogis(preds$ci.lb),
                   ci_ub = plogis(preds$ci.ub))

# Calculate y-positions relative to the data range
y_range <- range(plot_data$prob)
y_buffer <- 0.03 * diff(y_range)  # 3% of the total y-range as buffer

# Create publication-quality plot
p_journal <- ggplot(plot_data, aes(x = dur_ill)) +
  
  # Confidence band (light gray)
  geom_ribbon(aes(ymin = ci_lb, ymax = ci_ub), 
              fill = "gray85", alpha = 0.8) +
  
  # Regression line (black)
  geom_line(aes(y = prob), color = "black", linewidth = 1) +
  
  # Data points (dark blue)
  geom_point(data = response20_clean, 
             aes(y = e1/n1, size = sqrt(n1)),
             color = "#2166AC", alpha = 0.7, shape = 19) +
  
  
  # Adjusted annotations (moved higher)
  annotate("text", 
           x = 5, 
           y = 0.96,
           label = "Steep decline\n(β = -0.22/year***)", 
           color = "black", size = 4) +
  
  annotate("text", 
           x = 15, 
           y = 0.7,
           label = "Stabilization\n(β = +0.01, p = 0.77)", 
           color = "black", size = 4) +
  
  # Axis labels and titles
  labs(x = "Duration of illness (years)", 
       y = "Response Rates",
       caption = "***p < 0.001; Point sizes proportional to √(sample size)") +
  
  # Journal-style theme
  theme_classic(base_size = 12) +
  theme(
    panel.grid.major = element_line(linewidth = 0.2, color = "gray90"),
    axis.line = element_line(linewidth = 0.5),
    axis.title = element_text(face = "bold"),
    plot.caption = element_text(hjust = 0, size = 10),
    legend.position = "none"
  )

# Save as high-resolution TIFF (journal preferred format)
ggsave("Figure5.tiff", 
       plot = p_journal,
       width = 8.5,         # Standard single-column width
       height = 6,          # Optimal height
       units = "in",
       dpi = 600,           # High resolution
       compression = "lzw") # Lossless compression

ggsave("Figure5.png", 
       plot = p_journal,
       width = 8.5, 
       height = 6,
       units = "in",
       dpi = 300,           # Standard web resolution
       bg = "white")        # Transparent background if omitted


# Alternative: Save as PDF (vector format)
ggsave("Figure5.pdf", 
       plot = p_journal,
       width = 8.5,
       height = 6,
       device = cairo_pdf) 



###sensitivity 15 years

# Create variables for piecewise regression
response20_clean$duration_pre15 <- pmin(response20_clean$dur_ill, 15)  # 0-15 years
response20_clean$duration_post15 <- pmax(response20_clean$dur_ill - 15, 0)  # Years beyond 15

# Fit piecewise meta-regression
mreg_piecewise <- rma.glmm(
  measure = "PLO",
  xi = e1,
  ni = n1,
  mods = ~ duration_pre15 + duration_post15,
  data = response20_clean
)

summary(mreg_piecewise)

###sensitivity 8years

# Create variables for piecewise regression
response20_clean$duration_pre8 <- pmin(response20_clean$dur_ill, 8)  # 0-8 years
response20_clean$duration_post8 <- pmax(response20_clean$dur_ill - 8, 0)  # Years beyond 8

# Fit piecewise meta-regression
mreg_piecewise <- rma.glmm(
  measure = "PLO",
  xi = e1,
  ni = n1,
  mods = ~ duration_pre8 + duration_post8,
  data = response20_clean
)

summary(mreg_piecewise)

##
# CORRECTED: Create a new data frame for prediction
# duration_pre10 = min(actual_duration, 10)
# duration_post10 = max(0, actual_duration - 10)
new_data <- data.frame(
  Years = c(0, 5, 10, 15, 20),
  duration_pre10 = c(0, 5, 10, 10, 10),  # Caps at 10 years
  duration_post10 = c(0, 0, 0, 5, 10)    # Years beyond 10
)

# Get predictions
predictions <- predict(mreg_piecewise, 
                       newmods = cbind(new_data$duration_pre10, new_data$duration_post10),
                       transf = exp)

# Convert to probabilities
results <- data.frame(
  Years = new_data$Years,
  Response_Rate = predictions$pred / (1 + predictions$pred),
  CI_lower_rate = predictions$ci.lb / (1 + predictions$ci.lb),
  CI_upper_rate = predictions$ci.ub / (1 + predictions$ci.ub)
)

print(results)

####other check
# Create prediction data frame
new_data <- data.frame(
  dur_ill = c(0, 10, 20),
  duration_pre10 = c(0, 10, 10),    # For piecewise: min(dur_ill, 10)
  duration_post10 = c(0, 0, 10)     # For piecewise: max(0, dur_ill - 10)
)

# Get predictions on probability scale
predictions <- predict(mreg_piecewise, 
                       newmods = cbind(new_data$duration_pre10, new_data$duration_post10),
                       transf = transf.ilogit)

# Create clean results table
results <- data.frame(
  Years = new_data$dur_ill,
  Response_Rate = predictions$pred,
  CI_lower = predictions$ci.lb,
  CI_upper = predictions$ci.ub
)

# Print the results
print(results)





# ============================================================================
# Multiple regression in R 
#
# The exercises use palmerpenguins::penguins, restricted to Chinstrap penguins.
# Requires tidyverse, broom, and palmerpenguins to be installed.
# ============================================================================

	library(tidyverse)
	library(broom)
	library(palmerpenguins)
	
	theme_set(theme_bw(base_size = 12))

# ----------------------------------------------------------------------------
# 1. Prepare and explore the data
# ----------------------------------------------------------------------------
# Question: How does mean flipper length vary with body mass and sex
# in Chinstrap penguins?
#
# a. Create chinstrap_dat: keep Chinstrap penguins, remove missing values
#    in flipper_length_mm, body_mass_g, bill_depth_mm, and sex, and make
#    female the reference level for sex. Use this sample throughout.

chinstrap_dat <- penguins |>
	  filter(species == "Chinstrap") |>
	  drop_na(flipper_length_mm, body_mass_g, bill_depth_mm, sex) |>
	  mutate(sex = factor(sex, levels = c("female", "male")))

# b. Count the penguins of each sex.
	
chinstrap_dat |>
  count(sex)

# Answer: There is 34 male penguins and 34 female penguins.

# c. Plot body mass (x) and flipper length (y), colored by sex.

ggplot(
  data = chinstrap_dat,
  mapping = aes(x = body_mass_g, y = flipper_length_mm, color = sex)) +
  geom_point(alpha = 0.6) +
  labs(x = "Body mass (g)",
       y = "Flipper length (mm)",
       color = "Sex",
       title = "Flipper length and body mass by sex") +
  theme_classic()

# d. Describe the relationship and the overlap in body-mass ranges.

# Answer: There is some overlap but males tend to have more body mass and
# longer flipper length.

# ----------------------------------------------------------------------------
# 2. Fit and interpret an additive model 
# ----------------------------------------------------------------------------
# a. Fit an additive model using body mass and sex as predictors.

chinstrap_model_add <- lm(
  flipper_length_mm ~ body_mass_g + sex,
  data = chinstrap_dat)

tidy(chinstrap_model_add)

# b. Examine coefficients with 95% confidence intervals.

add_coefficients <- tidy(chinstrap_model_add, conf.int = TRUE)

add_coefficients

# c. Interpret each coefficient, including units and what is held constant.

# Answer: The intercept, 161 g, is the predicted female mean flipper length at
# 0 g. Body_mass_g is the slope of the line. So for every additional gram the
# flipper length will increase by 0.00864 mm. The male coefficient (sexmale) is
# 4.62 g. This the predicted male minus female difference at the same body mass.
# So at 0 g the mean flipper length is 161 + 4.62 = 165.62 g.
	
# d. Calculate the predicted change for a 100 g increase in body mass.

increase_of_100g <- add_coefficients |>
  filter(term == "body_mass_g") |>
  transmute(change_per_100g_mm = estimate * 100)

increase_of_100g

# Answer: If there is a 100 g increase of body mass, flipper length goes up by
# 0.864 mm.

# e. Does the sexmale confidence interval include zero? Interpret it.

add_coefficients |>
  filter(term == "sexmale") |>
  select(term, estimate, conf.low, conf.high, p.value)

# Answer: The sexmale confidence interval goes from 1.64 to 7.6 so does NOT
# include 0.

# f. What assumption is made about slopes?

# Answer: Females and males have the same slope.

# ----------------------------------------------------------------------------
# 3. Generate and plot predictions 
# ----------------------------------------------------------------------------
# a. Generate 100 masses within each sex's observed body-mass range.

generate_100_masses <- chinstrap_dat |>
  group_by(sex) |>
  reframe(
    body_mass_g = seq(
      min(body_mass_g),
      max(body_mass_g),
      length.out = 100))

# b. Generate predicted means and 95% confidence intervals.

predictions <- 	predict(
  chinstrap_model_add,
  newdata = generate_100_masses,
  interval = "confidence",
  level = 0.95)

prediction_bands <- bind_cols(generate_100_masses, predictions)

# c. Plot observations, predictions, and confidence ribbons.

ggplot(
  data = chinstrap_dat,
  mapping = aes(x = body_mass_g, y = flipper_length_mm, color = sex)) +
  geom_ribbon(data = prediction_bands,
              mapping = aes(x = body_mass_g,
                            ymin = lwr,
                            ymax = upr,
                            fill = sex,
                            group = sex),
              inherit.aes = FALSE,
              alpha = 0.18) +
  geom_point(alpha = 0.5) +
  geom_line(
    data = prediction_bands,
    mapping = aes(y = fit, group = sex),
    linewidth = 1.1) +
  labs(
    x = "Body mass (g)", y = "Flipper length (mm)",
    color = "Sex", fill = "Sex",
    title = "Predicted means with 95% pointwise confidence intervals") +
  theme_classic()

# d. Why are the predicted lines parallel?

# Answer: Because females and males have the same slope.

# e. What do the shaded bands describe?

# Answer: The standard deviation or confidence intervals of the slope.

# ----------------------------------------------------------------------------
# 4. Fit and evaluate an interaction model 
# ----------------------------------------------------------------------------
# a. Fit a model that allows the body-mass slope to differ by sex.

differ_by_sex <- lm(
  flipper_length_mm ~ body_mass_g * sex,
  data = chinstrap_dat
)

# b. Inspect coefficients and confidence intervals.

inspect_coefficients <- tidy(differ_by_sex, conf.int = TRUE)

inspect_coefficients
	
# c. Report the female slope, slope difference, and male slope.

# Answer: The intercept, 175 g, is the predicted female mean flipper length at
# 0 g. Body_mass_g is the slope of the female line. So for every additional gram
# the flipper length of females will increase by 0.00488 mm. The male
# coefficient (sexmale) is -17.8 g. This the predicted male minus female
# difference at the same body mass. So at 0 g the mean flipper length is
# 175 - 17.8 = 157.2 g. body_mass_g:sexmale, 0.00608, is the difference between
# the male and female body-mass slopes, in mm/g. So to obtain the male slope
# 0.00488 + 0.00608 = 0.01096 mm.

# d. Explain the change in the sexmale interpretation.
# Sexmale is male minus female for the body mass.	

# e. Compare AIC values and calculate the difference.

AIC(chinstrap_model_add, differ_by_sex)

# Answer: Since the difference of the AIC values are less than 2 (actually 0.4),
# it suggests that the models show similar support.

# f. Examine uncertainty in the interaction coefficient.

tidy(differ_by_sex, conf.int = TRUE) |>
  filter(term == "body_mass_g:sexmale") |>
  select(term, estimate, conf.low, conf.high, p.value)

# Answer: Since the confidence interval includes 0 the p-value is > 0.05. So
# The sexes are not statistically different from one another.

# g. Which model would you select, and why?

# Answer: I would select the first model, that uses body mass and sex as
# predictors, because the confidence internal does NOT include 0.
# Indicating that my results are statistically different.

# ----------------------------------------------------------------------------
# 5. Examine model diagnostics 
# ----------------------------------------------------------------------------
# Use the additive model for the following diagnostics.
# a. Inspect all four default diagnostic plots.

plot(chinstrap_model_add)

# b. Obtain fitted values and residuals.

add_results <- augment(chinstrap_model_add, data = chinstrap_dat)

# c. Plot residuals against body mass, colored by sex.

ggplot(
  data = add_results,
  mapping = aes(x = body_mass_g, y = .resid, color = sex)
) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(x = "Body mass (g)", y = "Residual (mm)", color = "Sex") +
  theme_classic()

# d. Describe any patterns in the residuals, including curvature,
#    changes in spread, or differences between sexes.

# Answer: There is curvature in the trends suggesting that a nonlinear
# relationship may be needed. Females appear to have a larger spread than males
# because they have a steeper curve than males. Since the lines are not around
# zero it suggests that they have different slopes.

# e. Examine the Q-Q plot. Are there substantial departures from the line?

plot(chinstrap_model_add, which = 2)

# Answer: Points in the middle follow the straight line suggested residuals are
# approximately distributed. However, points also deviate at the ends meaning
# the residuals may have unusually heavy tails or outliers.

# ----------------------------------------------------------------------------
# 6. Center and standardize numeric predictors 
# ----------------------------------------------------------------------------
# New question: How does mean flipper length vary with body mass and
# bill depth?
#
# a. Fit the model in original units.

original_units <- lm(
  flipper_length_mm ~ body_mass_g + bill_depth_mm,
  data = chinstrap_dat)

# b. Center each predictor using its mean.

center <- chinstrap_dat |>
  mutate(
    body_mass_c = body_mass_g - mean(body_mass_g),
    bill_depth_c = bill_depth_mm - mean(bill_depth_mm))

# c. Fit a model with centered predictors.

chinstrap_centered <- lm(
  flipper_length_mm ~ body_mass_c + bill_depth_c,
  data = centered)

# d. Standardize both predictors: subtract the mean, then divide by SD.

standardize <- centered |>
  mutate(
    body_mass_z = (body_mass_g - mean(body_mass_g)) / sd(body_mass_g),
    bill_depth_z = (bill_depth_mm - mean(bill_depth_mm)) / sd(bill_depth_mm)
  )

# e. Fit a model with standardized predictors.

chinstrap_standardized <- lm(
  flipper_length_mm ~ body_mass_z + bill_depth_z,
  data = standardize
)

# f. Examine the coefficients from all three models.
#    Interpret the intercept in the centered model and both slopes
#    in the standardized model. Include units and explain what
#    is held constant.

coefficient_comparison <- bind_rows(
  original = tidy(chinstrap_model_add),
  standardized = tidy(chinstrap_standardized),
  centered = tidy(chinstrap_centered),
  .id = "model"
) |>
  select(model, term, estimate, std.error)

coefficient_comparison

# The intercept in the centered model, 196 mm, is the predicted flipper length
# when both predictors are at their means. The slope for standardized body mass
# is 3.27 so for every 1 g increase in body mass the predicted flipper length
# increases by 3.27 mm. The slope for standardized bill depth is 2.16 mm. So for
# every 1 mm increase in bill depth the flipper length increases by 2.16 mm.

# g. Verify that the fitted values are equal across all three models,
# allowing for numerical rounding.

all.equal(
  fitted(original_units),
  fitted(chinstrap_centered)
)

all.equal(
  fitted(original_units),
  fitted(chinstrap_standardized)
)

# Answer: True
   
# h. Explain what happens to the slopes when you center or
#    standardize the predictors.

# Answer: When centering the predictors the slope remains unchanged. When
# standardizing the predictors the slope now changes to units of the standard
# deviation.

# Optional check of the means, SDs, and fit summaries:
	
	
# i. Would standardizing fix curvature or unequal residual variance?
# No! Curvature is fixed by using non-linear models and unequal residual
# variance is fixed by having less variable data.

# ============================================================================
# Optional extension if time:
# compare additive and interaction predictions visually
# ============================================================================
# Generate predictions on the same grid and plot models side by side.
	

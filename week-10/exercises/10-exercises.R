	# Linear and generalized additive mixed-effects models in R
	#
	# In the tutorial, we modeled log beak height using log wing length and taxon.
	# Here, we model log eelgrass biomass using depth and site. Each row is
	# one quadrat. Depth is already centered at 3 m in the setup below.
	#

	# Load packages for data wrangling, plotting, and fitting GAMMs.
	library(dplyr)
	library(ggplot2)
	library(mgcv)
	library(lme4)
	
	# Set the seed so everyone simulates the same dataset.
	set.seed(316)
	
	# Simulate one observation per quadrat at 12 eelgrass sites. 
	# All sites span 1–5 m, with different sample sizes. 
	# Create one row per site with its quadrat count and the values used to 
	# create group-level intercepts and slopes. 
	sites <- tibble::tibble(
	  site = factor(sprintf("Site %02d", 1:12)),
	  n_quadrats = c(5, 6, 8, 9, 10, 12, 14, 16, 18, 20, 24, 28),
	  intercept_shift = c(9, -8, 3, 6, -6, 4, -4, 1, 7, -3, -2, -7),
	  slope_shift = c(1, -2, 3, -4, 2, -3, 4, -1, 3, 1, -3, -2)
	)
	
	# Generate one row per quadrat. Depth ranges from 1 to 5 m, so depth_c is zero at 3 m.
	# Add Gaussian noise to the shared curve and site adjustments to simulate log biomass.
	eelgrass <- sites |>
	  group_by(site) |>
	  reframe(
	    depth_m = seq(1, 5, length.out = first(n_quadrats)),
	    depth_c = depth_m - 3,
	    log_biomass = 4.2 + first(intercept_shift) / 20 +
	      (-0.35 + first(slope_shift) / 20) * depth_c +
	      0.16 * depth_c^2 + rnorm(length(depth_c), sd = 0.14),
	    biomass = exp(log_biomass)
	  )
	
	# 1. Plot the data and compare complete pooling and no pooling----------------------------
	
	# Identify the response, predictor, and grouping variable. Make one plot
	# with a line for all quadrats and another with a separate line per site.
	# What does each approach assume about differences among sites?
	
# Response variable: Log biomass
# Predictor variable: Depth (m)
# Grouping variable: Site

	ggplot(eelgrass, aes(depth_m, log_biomass)) +
	  geom_point(aes(colour = site)) +
	  geom_smooth(method = "lm")
	
# Assumes every site has the same expected log biomass at a given depth. Hides
# differences among taxa.
	
	ggplot(eelgrass, aes(depth_m, log_biomass, colour = site)) +
	  geom_point() +
	  geom_smooth(method = "lm", se = FALSE)
	
# Estimates each intercept and slope at each site.
	
	# 2. Fit and interpret a random intercept -----------------------
	
	# Fit one shared depth slope with a random intercept for site.
	# Interpret the overall intercept, depth slope, site SD, and
	# residual SD. What does the random adjustment for Site 01 mean?
	
	m_intercept <- lme4::lmer(
	  log_biomass ~ depth_c + (1 | site),
	  data = eelgrass)
	
	summary(m_intercept)
	
# The overall intercept is the overall predicted log biomass at 3 m, where
# depth_c is zero.

# Depth slope is the change in log biomass if depth increases by 1 m.
	
# Site SD measures how much standard deviation of log biomass there is by site.
	
# Residual SD measures how much standard deviation there is of log biomass
# between each quadrat and that sites line.
	
# The random adjustment for Site 01 means calculating the fitted intercept.
	
	# 3. Plot overall and site predictions --------------------
	
	# Use predict() to generate predictions (like the tutorial). 
	# Plot the overall fitted line and the site-specific lines. 
	# Why are the lines parallel? 
	# Check the residuals against fitted values and inspect the Q–Q plot.
	
	eelgrass <- eelgrass |>
	  mutate(
	    fit_intercept = predict(m_intercept),
	    fit_overall = predict(m_intercept, re.form = NA)
	  )
	
	ggplot(eelgrass, aes(depth_m, log_biomass)) +
	  geom_point(aes(colour = site), alpha = 0.5) +
	  geom_line(aes(y = fit_intercept, colour = site)) +
	  geom_line(aes(y = fit_overall), colour = "black")
	
# The lines are parallel because they have the same slope.
	
	plot(m_intercept)
	
# Residuals vs. fitted: A lot more points under the line rather than over. Not
# evenly scattered around zero. The line may be missing curvature.
	
	qqnorm(residuals(m_intercept))
	qqline(residuals(m_intercept))

# Q-Q plot: Some systematic departures in the tails but also doesn't follow
# the line in the middle of the plot either.
	
	
	# 4. Fit a random slope and check the fit------------------------
	
	# Fit a model that lets the relationship between eelgrass biomass and depth vary by site 
	# 	(random slope); also include a random intercept. 
	# Compare fitted lines with the random-intercept only model. 
	# Inspect residual spread and the Q–Q plot.
	# Then look for patterns in residuals vs. depth within sites.
	
	m_slopes <- lmer(log_biomass ~ depth_c + (1 + depth_c | site), data = eelgrass)
	
	eelgrass <- eelgrass |>
	  mutate(
	    fit_slopes = predict(m_slopes),
	    resid_slopes = residuals(m_slopes)
	  )
	
	AIC(m_intercept, m_slopes)
	
# m_intercept has a larger AIC value (143) in comparison to m_slopes (128). So
# the random intercept and slope model is better to display the data.
	
	plot(m_slopes)

# Residuals vs. fitted: More points under the line rather than over. However,
# better than the last one. Not evenly scattered around zero since more are
# clustered in the middle. The line may be missing curvature but less so than
# the previous model.
	
	qqnorm(residuals(m_intercept))
	qqline(residuals(m_intercept))
	
	# Q-Q plot: Some systematic departures in the tails but also doesn't follow
	# the line in the middle of the plot either. Looks the same as the last model.

	# 5. Fit and check two GAMMs ---------------------------------------------
	# Fit a shared smooth of depth with a random intercept for site.
	# Then fit a second GAMM that also includes a random slope for depth.
	# Plot the fitted curves from both GAMMs within each site.
	#
	# At Site 12, compare residuals from the linear mixed model and the
	# GAMM with random intercepts and slopes. Does the U-shape weaken
	# after adding the smooth?
	#
	# Run k.check() on both GAMMs. Focus on the depth smooth and explain
	# whether the results give you a reason to try a larger k.
	
	d_gamm <- eelgrass |>
	  dplyr::ungroup() |>
	  dplyr::mutate(site = factor(site),
	  depth_c_centered = depth_c - mean(depth_c))

	
	# random intercept only
	m_gamm_int <- mgcv::gam(
	  log_biomass ~ s(depth_c_centered, k = 10) +
	    s(site, bs = "re"),
	  data = d_gamm,
	  method = "REML"
	)
	
	# random intercept and separate curve (with shared curvature) by group:
	m_gamm_slope <- mgcv::gam(
	  log_biomass ~ s(depth_c_centered, k = 10) +
	    s(site, bs = "re") +
	    s(site, depth_c_centered, bs = "re"),
	  data = d_gamm,
	  method = "REML"
	)
	
	# create prediction grids for each site
	pred_gamm <- d_gamm |>
	  group_by(site) |>
	  summarize(
	    depth_c_centered = list(seq(
	      min(depth_c_centered),
	      max(depth_c_centered),
	      length.out = 100
	    )),
	    .groups = "drop"
	  ) |>
	  tidyr::unnest(depth_c_centered)
	
	# predict from both models
	pred_gamm$random_intercept_mod <- predict(
	  m_gamm_int,
	  newdata = pred_gamm
	)
	
	pred_gamm$random_intercept_slope_mod <- predict(
	  m_gamm_slope,
	  newdata = pred_gamm
	)
	
	# plot fitted curves within each site
	ggplot() +
	  geom_point(
	    data = d_gamm,
	    aes(x = depth_c_centered, y = log_biomass),
	    alpha = 0.25
	  ) +
	  geom_line(
	    data = pred_gamm,
	    aes(x = depth_c_centered,
	        y = random_intercept_mod,
	        colour = "Random intercept"),
	    linewidth = 0.9
	  ) +
	  geom_line(
	    data = pred_gamm,
	    aes(x = depth_c_centered,
	        y = random_intercept_slope_mod,
	        colour = "Random intercept + slope"),
	    linewidth = 0.9
	  ) +
	  facet_wrap(~site, scales = "free") +
	  scale_colour_manual(values = c(
	    "Random intercept" = "#0072B2",
	    "Random intercept + slope" = "#D55E00"
	  )) +
	  labs(
	    x = "Centered depth",
	    y = "Log biomass",
	    colour = NULL
	  ) +
	  theme_bw() +
	  theme(legend.position = "bottom")
	
	# compare at site 12
	residual_comparison <- d_gamm |>
	  mutate(
	    LMM_residuals = residuals(m_slopes),
	    GAMM_residuals = residuals(m_gamm_slope)
	  ) |>
	  filter(site == "12")
	
	# Check random-intercept GAMM
	k.check(m_gamm_int)
	
	# Check random-intercept + slope GAMM
	k.check(m_gamm_slope)

	# 6. Summarize the results --------------------------------------------------
	# In three sentences, describe how predicted log biomass changes with
	# depth, how the fitted curves differ among sites, and what the Site 12
	# residual plots show about adding a smooth.
	

	# Optional if you have time class: refit using nlme -------------------
	
	# Try writing the same random-intercept model with a separate random
	# formula. Compare the fixed coefficients with lme4::fixef(m_intercept).
	
	
	# Optional if you have time class: fit a shared smooth with gamm() -----

# Week 11: Independent exercises -- publication-quality figures and maps ----
# Answer key 
#
# Today you will investigate patterns in simulated sea turtle nesting activity
# along the southeastern US Atlantic coast. Note, the data are simulated.
#
# Unlike the tutorial, you will decide which graphical approaches best
# communicate the results. Refer to the tutorial and R help as needed.
# Run the setup code, then write your own code under each exercise.

	# 0. Setup and data exploration -------------------------------------

	if (!requireNamespace("pacman", quietly = TRUE)) {
	  install.packages("pacman")
	}
	pacman::p_load(ggplot2, dplyr, tibble, tidyr, sf, rnaturalearth, patchwork, here, marmap)
	
	if (!requireNamespace("rnaturalearthhires", quietly = TRUE)) {
	  install.packages("rnaturalearthhires",
	                   repos = "https://ropensci.r-universe.dev")
	}

	# data
	# approximate locations of coastal areas, not exact nest locations.
	beaches <- tribble(
	  ~beach,           ~longitude, ~latitude, ~state,           ~beach_km,
	  "Cape Hatteras",       -75.53,     35.25, "North Carolina",       12,
	  "Ocracoke",            -75.94,     35.12, "North Carolina",       15,
	  "Emerald Isle",        -76.96,     34.67, "North Carolina",        9,
	  "Wrightsville",        -77.79,     34.21, "North Carolina",        5,
	  "Pawleys Island",      -79.12,     33.43, "South Carolina",        6,
	  "Isle of Palms",       -79.77,     32.79, "South Carolina",       10,
	  "Folly Beach",         -79.94,     32.65, "South Carolina",        8,
	  "Edisto Beach",        -80.31,     32.49, "South Carolina",        7,
	  "Tybee Island",        -80.85,     32.00, "Georgia",               5,
	  "Jekyll Island",       -81.41,     31.06, "Georgia",              12,
	  "Amelia Island",       -81.44,     30.60, "Florida",              10,
	  "Jacksonville Beach",  -81.39,     30.29, "Florida",               8,
	  "St. Augustine",       -81.27,     29.85, "Florida",              11,
	  "Flagler Beach",       -81.13,     29.48, "Florida",               9
	)

	# simulate monthly nest counts over two nesting seasons. 
	# all beaches are assumed to have been surveyed along their full listed length each month.
	set.seed(316)
	
	nesting <- tidyr::expand_grid(
	  beach = beaches$beach,
	  year = c(2025, 2026),
	  month = 5:8) |>
	  left_join(beaches, by = "beach") |>
	  mutate(
	    month_name = factor(month.abb[month], levels = month.abb[5:8]),
	    seasonal_rate = c(2, 7, 10, 4)[month - 4],
	    nests = rpois(n(), lambda = beach_km * seasonal_rate *
	                    exp(0.16 * (35 - latitude)) *
	                    if_else(year == 2026, 1.2, 1))) |>
	  select(-seasonal_rate)
	
	glimpse(nesting)

	
	# 1. Prepare data for visualization --------------------------------
	
	# a. Calculate the total number of nests at each beach in each year.
	#    Retain the beach length, state and geographic coordinates.
	
	# b. Calculate annual nests per kilometer of surveyed beach.
	#    Save the resulting data frame as annual_nesting.
	
	# c. Create another data frame with total nest counts for each month and
	#    year across all beaches. Save it as monthly_nesting.
	
	# d. Identify the beach with the highest nests per kilometer in 2026.
	#
	# Hint: group_by(), summarise(), mutate(), filter() and arrange() are useful.
	# Check that annual_nesting contains 28 rows and monthly_nesting has 8 rows.
	
	# example solution:
	annual_nesting <- nesting |>
	  group_by(beach, year, beach_km, state, longitude, latitude) |>
	  summarise(total_nests = sum(nests), .groups = "drop") |>
	  mutate(nests_per_km = total_nests / beach_km)
	
	monthly_nesting <- nesting |>
	  group_by(year, month, month_name) |>
	  summarise(total_nests = sum(nests), .groups = "drop") |>
	  arrange(year, month)
	
	stopifnot(nrow(annual_nesting) == 28, nrow(monthly_nesting) == 8)

	# identify the highest density (retain ties, if any)
	
	highest_2026 <- annual_nesting |>
	  filter(year == 2026) |>
	  slice_max(nests_per_km, n = 1)
	
	highest_2026

	
	# 2. Communicate change through time --------------------------------------
	
	# Create a figure that answers: How did the timing and magnitude of nesting
	# activity differ between the two simulated years?
	#
	# a. Decide on a suitable plot type for monthly_nesting. Show both years
	#    in the same panel. Make sure months appear in chronological order.
	
	# b. Use a color palette that distinguishes the years. Consider using a
	#    second aesthetic (e.g., linetype or shape) so the figure can also be
	#    interpreted without color.
	
	# c. Create a reusable publication theme. Choose appropriate font sizes,
	#    axis formatting and legend placement. Include units where applicable.
	
	# d. Annotate one result you think is worth highlighting, using the data
	#    rather than an arbitrary annotation. Save the final plot as time_plot.
	#
	
	# example solution:
	year_colors <- c("2025" = "#0072B2", "2026" = "#A85200")
	
	theme_publication <- theme_bw(base_size = 11) +
	  theme(
	    panel.grid = element_blank(),
	    axis.title = element_text(size = 12),
	    axis.text = element_text(size = 10, colour = "black"),
	    panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.6),
	    legend.position = "bottom",
	    plot.tag = element_text(face = "bold", size = 13)
	  )
	
	peak <- monthly_nesting |>
	  slice_max(total_nests, n = 1, with_ties = FALSE)
	
	time_plot <- 
	  ggplot(monthly_nesting,
	         aes(month_name, total_nests, group = factor(year))) +
	  geom_line(aes(colour = factor(year))) +
	  geom_point(aes(colour = factor(year)), size = 2) +
	  scale_colour_manual(values = year_colors, name = "Year") +
	  geom_text(
	    data = peak,
	    aes(label = paste0("Peak: ", total_nests, " nests")),
	    vjust = -0.7, size = 4
	  ) +
	  scale_y_continuous(expand = expansion(mult = c(0.05, 0.17))) +
	  labs(
	    x = "Month",
	    y = expression(atop("Total nests", "(14 beaches)"))
	  ) +
	  theme_publication +
	  theme(legend.position = "none") +
	  annotate(
	    "text",
	    x = Inf,
	    y = Inf,
	    label = c("2025", "2026"),
	    colour = unname(year_colors[c("2025", "2026")]),
	    fontface = "bold",
	    hjust = 1.2,
	    vjust = c(1.5, 3.2),
	    size = 4
	  )
	
	time_plot

	# inspect the peak month and seasonal totals in each year.
	monthly_nesting |> group_by(year) |> slice_max(total_nests, n = 1)
	monthly_nesting |> group_by(year) |> summarise(season_total = sum(total_nests))

	# In one sentence, describe the main result communicated by your figure.
	# Example answer: Nesting activity is highest in July in both simulated
	# seasons, with greater overall nesting activity in 2026.

	
	# 3. Map geographic patterns --------------------------------------------
	
	# Where was nesting density highest, and how did its spatial pattern differ between years?
	#
	# a. Obtain state boundaries for North Carolina, South Carolina, Georgia
	#    and Florida from Natural Earth (or another source used in the tutorial).
	
	# b. Convert annual_nesting to an sf object. Assign the correct CRS for
	#    the coordinates. Use st_crs() to inspect the CRS.
	
	# c. Create a map of nesting density in both years. Use facet_wrap() to
	#    create one panel per year. Choose how to represent nests per kilometer
	#    (color or size). Use a common scale so the panels can be compared.
	
	# d. Choose geographic limits that include all beaches while minimizing
	#    unnecessary land or ocean area. Use coord_sf() and apply your theme.
	#    Keep the density legend visible and give it a descriptive title.
	
	# e. Create another version with maps in one column (two rows).
	
	# f. Save these plots as nesting_map and nesting_map_vertical, respectively.
	#
	# Suggested starting limits (you may change them):
	coast_lon <- c(-82.2, -74.8)
	coast_lat <- c(28.9, 35.8)
	
	# Hint: with longitude/latitude limits, set default_crs = st_crs(4326).
	# A geographic display CRS (4326) is sufficient here; no UTM transformation
	# is required. The region spans more than one UTM zone.
	
	# Example solution:
	
	land_se <- ne_states(country = "United States of America", returnclass = "sf") |>
	  filter(name %in% c("North Carolina", "South Carolina", "Georgia", "Florida"))
	
	annual_sf <- st_as_sf(annual_nesting, coords = c("longitude", "latitude"),
	                      crs = 4326, remove = FALSE)
	st_crs(annual_sf)
	
	nesting_map <- 
		ggplot() +
	  geom_sf(data = land_se, fill = "grey90", colour = "grey55", linewidth = 0.25) +
	  geom_sf(data = annual_sf, aes(colour = nests_per_km), size = 3) +
	  scale_colour_viridis_c(option = "viridis", name = "Nests per km") +
	  facet_wrap(~year, nrow = 1) +
	  coord_sf(crs = st_crs(4326), default_crs = st_crs(4326),
	           xlim = coast_lon, ylim = coast_lat, expand = FALSE) +
	  labs(x = "Longitude", y = "Latitude") +
		scale_x_continuous(
    	breaks = seq(-82, -76, by = 2),
    	labels = function(x) abs(x)) +
  	scale_y_continuous(
    	breaks = seq(29, 35, by = 2),
    	labels = function(x) x) +
  	labs(
    	x = "Longitude (°W)",
    	y = "Latitude (°N)"
  	) +
	  theme_publication +
	  theme(legend.title = element_text(size = 10),
	        strip.background = element_blank(),
	        strip.text = element_text(face = "bold"))
	
	nesting_map
	
	# nesting map vertical
	nesting_map_vertical <- 
		ggplot() +
	  geom_sf(data = land_se, fill = "grey90", colour = "grey55", linewidth = 0.25) +
	  geom_sf(data = annual_sf, aes(colour = nests_per_km), size = 3) +
	  scale_colour_viridis_c(option = "viridis", name = "Nests per km") +
	  facet_wrap(~year, nrow = 2) +
	  coord_sf(crs = st_crs(4326), default_crs = st_crs(4326),
	           xlim = coast_lon, ylim = coast_lat, expand = FALSE) +
	  labs(x = "Longitude", y = "Latitude") +
		scale_x_continuous(
    	breaks = seq(-82, -76, by = 2),
    	labels = function(x) abs(x)) +
  	scale_y_continuous(
    	breaks = seq(29, 35, by = 2),
    	labels = function(x) x) +
  	labs(
    	x = "Longitude (°W)",
    	y = "Latitude (°N)"
  	) +
		geom_text(
  		data = tibble(year = c(2025, 2026)),
  		aes(label = year),
  		x = -75.1,
  		y = 29.2,
  		hjust = 1,
  		vjust = 0,
  		fontface = "bold",
  		size = 4) +
	  theme_publication +
		theme(
		  legend.title = element_text(size = 10),
		  strip.background = element_blank(),
		  strip.text = element_blank()
		)
	
	nesting_map_vertical
	
	# Why is it important to use the same density scale in both year panels?
	# Would the map answer the same question if you used raw nest totals?
	#
	# Answer: A shared color scale ensures that the same color represents the
	# same nesting density in both years, allowing direct comparisons between
	# panels. In ggplot2, a common color scale is used automatically when
	# faceting a plot. However, when combining independently created plots
	# using patchwork, we need to explicitly specify the same color palette
	# and scale limits to ensure that the colors are comparable.
	#
	# Raw nest totals describe abundance rather than density. Longer beaches
	# may have more nests simply because a greater length of beach was surveyed.
	# Calculating nests per kilometer accounts for differences in beach length
	# and allows for more meaningful comparisons among beaches.
	
	# Example answer: Nesting density is generally higher at southern
	# beaches than at northern beaches in both simulated years.
	# The spatial pattern is broadly similar between years, but
	# nesting density is generally higher in 2026.
	
	
	# 4. Combine figures and prepare publication quality figure ------------------
	
	# a. Combine time_plot and nesting_map using patchwork (choose which you prefer - the horizontal or vertical maps). 
	#    Choose a horizontal or vertical layout that makes both figures legible. 
	#		 The map already has year facet labels; add panel tags to distinguish the two plots.
	
	# b. Ensure the text, line widths and other non-data elements are consistent.
	#    Adjust layout, legends and margins if needed. Save as pub_figure.
	
	# c. Write a stand-alone caption that explains the simulated data, the
	#    quantity shown in each plot and how to interpret the map aesthetic.
	
	# d. Export the figure as a PDF and as a PNG at 300 dpi. Choose dimensions
	#    appropriate for a report page. Open at least one saved file and revise
	#    the figure if any elements overlap or are difficult to read.

	output_dir <- here::here("week-11", "exercises", "figures")
	dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

	# example solution:
	pub_figure <- 
	  (nesting_map_vertical | time_plot) +
	  plot_layout(
	    widths = c(1.2, 1.5)
	  ) +
	  plot_annotation(
	    tag_levels = "a",
	    tag_prefix = "(",
	    tag_suffix = ")"
	  ) &
	  theme(
	    plot.margin = margin(5, 5, 5, 5),
	    plot.tag = element_text(face = "bold", size = 13)
	  )

	pub_figure

	ggsave(file.path(output_dir, "nesting_figure.pdf"), pub_figure,
	       width = 8, height = 9, units = "in", bg = "white")
	
	ggsave(file.path(output_dir, "nesting_figure.png"), pub_figure,
	       width = 8, height = 9, units = "in", dpi = 300, bg = "white")

	# open the saved PDF interactively and inspect the layout. Fix any issues

	if (interactive()) browseURL(file.path(output_dir, "nesting_figure.pdf"))

	ggsave(file.path(output_dir, "nesting_figure.pdf"), pub_figure,
	       width = 12, height = 6, units = "in", bg = "white")
	
	if (interactive()) browseURL(file.path(output_dir, "nesting_figure.pdf"))

	# Caption: Temporal and spatial variation in simulated sea turtle nesting
	# activity at 14 beaches along the southeastern US Atlantic coast in
	# 2025 and 2026. (a) Seasonal nesting density (total nests from May to
	# August per kilometer of surveyed beach). Each point represents a beach,
	# with color indicating nesting density on a shared scale across years.
	# (b) Monthly total nest counts across all 14 beaches from May to August,
	# with colors distinguishing years.

	
	# 5. Critically evaluate your figure -----------------------------------
	# Imagine the journal you are submitting your manuscript to is printed
	# in grayscale. What information would be difficult to interpret?
	# Revise your figure to improve accessibility and readability, and save
	# the revised figure.
	#
	# Example solution: Both the time plot and map rely on color
	# to communicate information. In grayscale, differences in
	# nesting density and between years may be difficult to distinguish.
	# Revise the map to represent nesting density by point area
	# and the time plot to distinguish years using point shapes
	# rather than color.
		
	nesting_map_accessible <- 
		ggplot() +
	  geom_sf(data = land_se, fill = "grey90", colour = "grey55", linewidth = 0.25) +
	  geom_sf(data = annual_sf, aes(size = nests_per_km), colour = "black") +
	  scale_size_area(max_size = 5, name = "Nests per km") +
	  facet_wrap(~year, nrow = 2) +
	  coord_sf(crs = st_crs(4326), default_crs = st_crs(4326),
	           xlim = coast_lon, ylim = coast_lat, expand = FALSE) +
	  labs(x = "Longitude", y = "Latitude") +
	  theme_publication +
		geom_text(
  		data = tibble(year = c(2025, 2026)),
  		aes(label = year),
  		x = -75.1,
  		y = 29.2,
  		hjust = 1,
  		vjust = 0,
  		fontface = "bold",
  		size = 4) +
		scale_x_continuous(
    	breaks = seq(-82, -76, by = 2),
    	labels = function(x) abs(x)) +
  	scale_y_continuous(
    	breaks = seq(29, 35, by = 2),
    	labels = function(x) x) +
  	labs(
    	x = "Longitude (°W)",
    	y = "Latitude (°N)"
  	) +
	  theme_publication +
		theme(
		  legend.title = element_text(size = 10),
		  strip.background = element_blank(),
		  strip.text = element_blank()
		)
	
	time_plot_accessible <-
		ggplot(monthly_nesting,
  	       aes(month_name, total_nests, group = factor(year))) +
  	geom_line() +
  	geom_point(
  	  aes(shape = factor(year)),
  	  size = 2.5) +
  	scale_shape_manual(
  	  values = c("2025" = 16, "2026" = 17),
  	  name = NULL) +
  	geom_text(
  	  data = peak,
  	  aes(label = paste0("Peak: ", total_nests, " nests")),
  	  vjust = -0.7, size = 4) +
  	scale_y_continuous(
  	  expand = expansion(mult = c(0.05, 0.17))) +
  	labs(
  	  x = "Month",
  	  y = expression(atop("Total nests", "(14 beaches)"))) +
  	theme_publication +
  	theme(
  	  legend.position = "inside",
  	  legend.position.inside = c(0.98, 0.98),
  	  legend.justification = c(1, 1),
  	  legend.background = element_blank(),
  	  legend.key = element_blank(),
  	  legend.text = element_text(size = 10),
  	  legend.key.width = grid::unit(1, "cm")
  	)

	accessible_figure <- 
	   (nesting_map_accessible | time_plot_accessible) +
	  		plot_layout(
	    		widths = c(1.2, 1.5)) +
	  		plot_annotation(
	  		  tag_levels = "a",
	  		  tag_prefix = "(",
	  		  tag_suffix = ")"
	  		) &
	  		theme(
	  		  plot.margin = margin(5, 5, 5, 5),
	  		  plot.tag = element_text(face = "bold", size = 13)
	  		)

	ggsave(
  	file.path(output_dir, "accessible_figure.pdf"),
  	plot = accessible_figure,
  	width = 12,
  	height = 6,
  	units = "in",
  	bg = "white")
	
	if (interactive()) browseURL(file.path(output_dir, "accessible_figure.pdf"))

	# Revised caption: Temporal and spatial variation in simulated sea turtle
	# nesting activity at 14 beaches along the southeastern US Atlantic coast
	# in 2025 and 2026. (a) Seasonal nesting density (total nests from May to
	# August per kilometer of surveyed beach). Each point represents a beach,
	# with point area proportional to nesting density on a shared scale across
	# years. (b) Monthly total nest counts across all 14 beaches from May to
	# August, with point shapes distinguishing years.
	

	# 6. Adding bathymetry to maps (optional, if time)  -------------------------------
	# How does water depth vary in the coastal waters adjacent to sea turtle
	# nesting beaches?
	#
	# a. Obtain NOAA bathymetry using the same spatial extent as our
	# previous maps.
	# b. Convert the bathymetry data into a data frame for ggplot2.
	# c. Convert negative elevations to positive water depths.
	#		 Remove terrestrial elevations by assigning them NA.
	# d. Convert beach locations to an sf object.
	# e. Create a map showing bathymetry, land, and nesting beaches.
	# f. Interpret the map. Where are the shallowest and deepest waters?
	# 	 How does water depth change with distance from the coastline?
	
	# Example solution:
	
	bathy <- marmap::getNOAA.bathy(
	  lon1 = coast_lon[1],
	  lon2 = coast_lon[2],
	  lat1 = coast_lat[1],
	  lat2 = coast_lat[2],
	  resolution = 1,
	  keep = TRUE
	)

	bathy_grid <- marmap::as.xyz(bathy)

	names(bathy_grid) <- c("longitude", "latitude", "elevation_m")

	bathy_grid <- bathy_grid |>
	  mutate(
	    depth_m = if_else(elevation_m < 0, -elevation_m, NA_real_)
	  )
	
	beaches_sf <- st_as_sf(
	  beaches,
	  coords = c("longitude", "latitude"),
	  crs = 4326,
	  remove = FALSE
	)
	
	bathy_map <- 
	  ggplot() +
	  geom_raster(
	    data = bathy_grid,
	    aes(x = longitude, y = latitude, fill = depth_m)) +
	  geom_sf(
	    data = land_se, 
	    fill = "grey90", 
	    colour = "grey55", 
	    linewidth = 0.25) +
	  geom_sf(
	    data = beaches_sf,
	    shape = 21,
	    fill = "black",
	    colour = "white",
	    size = 3) +
	  scale_fill_viridis_c(
	    option = "cividis",
	    direction = -1,
	    na.value = "transparent",
	    name = "Depth (m)") +
	  coord_sf(
	    crs = st_crs(4326),
	    default_crs = st_crs(4326),
	    xlim = coast_lon,
	    ylim = coast_lat,
	    expand = FALSE) +
	  scale_x_continuous(
	    breaks = seq(-82, -76, by = 2),
	    labels = function(x) abs(x)) +
	  scale_y_continuous(
	    breaks = seq(29, 35, by = 2)) +
	  labs(
	    x = "Longitude (°W)",
	    y = "Latitude (°N)") +
	  theme_publication +
	  theme(
	    legend.position = "right",
	    legend.title = element_text(size = 10))
	
	bathy_map

	# Example answer: Waters are shallowest near the coastline
	# and across the continental shelf, and deepest farther offshore.
	# Water depth generally increases with distance from the coast,
	# although the rate of increase varies geographically because
	# the width of the continental shelf varies along the coastline.
# Week 11: Independent exercises -- publication-quality figures and maps ----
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
	
	nesting |>
	  group_by(beach, year, beach_km, state, longitude, latitude) |>
	  summarise(total_nests = sum(nests), .groups = "drop")
	
	# b. Calculate annual nests per kilometer of surveyed beach.
	#    Save the resulting data frame as annual_nesting.
	
	annual_nesting <- nesting |>
	  group_by(beach, year, beach_km, state, longitude, latitude) |>
	  summarise(total_nests = sum(nests), .groups = "drop") |>
	  mutate(nests_per_km = total_nests / beach_km)
	
	# c. Create another data frame with total nest counts for each month and
	#    year across all beaches. Save it as monthly_nesting.
	
	monthly_nesting <- nesting |>
	  group_by(year, month, month_name) |>
	  summarise(total_nests = sum(nests), .groups = "drop") |>
	  arrange(year, month)
	
	# d. Identify the beach with the highest nests per kilometer in 2026.
	#
	# Hint: group_by(), summarise(), mutate(), filter() and arrange() are useful.
	# Check that annual_nesting contains 28 rows and monthly_nesting has 8 rows.
	
	annual_nesting |>
	  filter(year == 2026) |>
	  slice_max(nests_per_km, n = 1)
	
	# Flagler Beach had 66.3 nests per kilometer which was the highest in 2026.
	
	# 2. Communicate change through time --------------------------------------
	
	# Create a figure that answers: How did the timing and magnitude of nesting
	# activity differ between the two simulated years?
	#
	# a. Decide on a suitable plot type for monthly_nesting. Show both years
	#    in the same panel. Make sure months appear in chronological order.
	
	ggplot(monthly_nesting,
	       aes(month_name, total_nests, group = factor(year))) +
	  geom_line(aes(colour = factor(year))) +
	  geom_point(aes(colour = factor(year)), size = 2) +
	  theme_classic()
	        
	# b. Use a color palette that distinguishes the years. Consider using a
	#    second aesthetic (e.g., linetype or shape) so the figure can also be
	#    interpreted without color.
	
	# c. Create a reusable publication theme. Choose appropriate font sizes,
	#    axis formatting and legend placement. Include units where applicable.
	
	# d. Annotate one result you think is worth highlighting, using the data
	#    rather than an arbitrary annotation. Save the final plot as time_plot.
	
	# e. In one sentence, describe the main result communicated by your figure.

	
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
	# g. Why is it important to use the same density scale in both year panels?
	# 	 Would the map answer the same question if you used raw nest totals?
	
	# Suggested starting limits (you may change them):
	coast_lon <- c(-82.2, -74.8)
	coast_lat <- c(28.9, 35.8)
	
	# Hint: with longitude/latitude limits, set default_crs = st_crs(4326).
	# A geographic display CRS (4326) is sufficient here; no UTM transformation
	# is required. The region spans more than one UTM zone.
	
	

	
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


	
	# 5. Critically evaluate your figure -----------------------------------
	
	# Imagine the journal you are submitting your manuscript to is printed
	# in grayscale. What information would be difficult to interpret?
	# Revise your figure to improve accessibility and readability, and save
	# the revised figure.
	

	# 6. Adding bathymetry to maps (optional, if time)  -------------------------------
	# How does water depth vary in the coastal waters adjacent to sea turtle
	# nesting beaches?
	#
	# a. Obtain NOAA bathymetry using the same spatial extent as our
	# previous maps.
	#
	# b. Convert the bathymetry data into a data frame for ggplot2.
	#
	# c. Convert negative elevations to positive water depths.
	#		 Remove terrestrial elevations by assigning them NA.
	#
	# d. Convert beach locations to an sf object.
	#
	# e. Create a map showing bathymetry, land, and nesting beaches.
	#
	# f. Interpret the map. Where are the shallowest and deepest waters?
	# 	 How does water depth change with distance from the coastline?
	
	
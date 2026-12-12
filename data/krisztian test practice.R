# London ASB mock exam practice; actual datasets required.
# Run in order. Optional examples are commented out.

# ---- install ----
# install.packages(c("tidyverse", "sf", "janitor", "readxl",
#                    "ggspatial", "spdep", "lmtest"))
# # Optional, only for extensions:
# install.packages(c("spatstat.geom", "spatstat.explore", "dbscan",
#                    "spatialreg", "GWmodel"))

#install.packages(c("ggspatial", "spdep", "lmtest"))
# ---- libraries ----
library(tidyverse)
library(sf)
library(janitor)
library(ggspatial)
library(spdep)
set.seed(2026)


# ---- import ----
asb <- read_csv("C:/Users/krisz/Documents/Krisztian_answers/test 3/krisztian_answers/data/asb.csv", show_col_types = FALSE)
msoa <- st_read("C:/Users/krisz/Documents/Krisztian_answers/test 3/krisztian_answers/data/msoa.geojson", quiet = TRUE)
london <- st_read("C:/Users/krisz/Documents/Krisztian_answers/test 3/krisztian_answers/data/london.geojson", quiet = TRUE)
population <- read_csv("C:/Users/krisz/Documents/Krisztian_answers/test 3/krisztian_answers/data/population.csv", show_col_types = FALSE)
deprivation <- read_csv("C:/Users/krisz/Documents/Krisztian_answers/test 3/krisztian_answers/data/deprivation.csv", show_col_types = FALSE)



# ---- explore ----
head(asb)
names(asb)
str(asb)
dim(asb)
names(msoa)
names(population)
names(deprivation)


# ---- clean ----
asb <- clean_names(asb)
msoa <- clean_names(msoa)
population <- clean_names(population)
deprivation <- clean_names(deprivation)

# Inspect the period and ASB category before filtering.
# This assumes standard police CSV headings after clean_names().
table(asb$crime_type, useNA = "ifany")
sort(unique(asb$month))

asb_only <- asb %>%
  filter(str_to_lower(str_trim(crime_type)) == "anti-social behaviour",
         !is.na(month), str_detect(month, "^\\d{4}-(0[1-9]|1[0-2])$"))

# Use the supplied observation period, or explicitly choose dates.
# For a selected year, replace this line with e.g. asb_only <-
# filter(asb_only, str_starts(month, "2025-")) if that year exists.
study_months <- sort(unique(asb_only$month))
stopifnot(length(study_months) > 0)
print(study_months)

# Count records by month to check gaps and coverage.
count(asb_only, month)

asb_clean <- asb_only %>%
  mutate(longitude = as.numeric(longitude),
         latitude = as.numeric(latitude)) %>%
  filter(is.finite(longitude), is.finite(latitude),
         between(longitude, -180, 180),
         between(latitude, -90, 90),
         !(longitude == 0 & latitude == 0))

nrow(asb_only)
nrow(asb_clean)
nrow(asb_only) - nrow(asb_clean)


# ---- crs ----
asb_points <- st_as_sf(asb_clean,
                       coords = c("longitude", "latitude"),
                       crs = 4326)
# British National Grid: metres.
asb_points <- st_transform(asb_points, 27700)
msoa <- st_make_valid(st_transform(msoa, 27700))
london <- st_make_valid(st_transform(london, 27700))

st_crs(asb_points)
st_crs(msoa)


# ---- london ----
london_boundary <- st_union(st_geometry(london))
centres <- st_point_on_surface(st_geometry(msoa))
london_msoa <- msoa[lengths(st_within(centres, london_boundary)) > 0, ]
stopifnot(nrow(london_msoa) > 0,
          "msoa21cd" %in% names(london_msoa),
          !anyDuplicated(london_msoa$msoa21cd))

plot(st_geometry(london_msoa), border = "grey60")
# Restrict incidents to the selected study polygons.
inside <- lengths(st_within(asb_points, st_union(london_msoa))) > 0
asb_london <- asb_points[inside, ]
nrow(asb_points) - nrow(asb_london)
plot(st_geometry(asb_london), add = TRUE, pch = 16, cex = 0.15)


# ---- count ----
# Each mapped incident should belong to at most one MSOA.
membership <- st_within(asb_london, london_msoa)
table(lengths(membership))
stopifnot(all(lengths(membership) <= 1))

asb_joined <- st_join(asb_london, london_msoa["msoa21cd"],
                      join = st_within, left = FALSE)

asb_counts <- asb_joined %>%
  st_drop_geometry() %>%
  count(msoa21cd, name = "asb_count")

london_msoa <- london_msoa %>%
  left_join(asb_counts, by = "msoa21cd") %>%
  mutate(asb_count = replace_na(asb_count, 0L))

sum(london_msoa$asb_count)
nrow(asb_london) - nrow(asb_joined)
summary(london_msoa$asb_count)


# ---- prepare-census ----
# pop_raw <- read_csv("data/TS001_MSOA.csv")
# dep_raw <- read_csv("data/TS011_MSOA.csv")
# names(pop_raw)
# names(dep_raw)
#
# # Edit these example source column names to match your actual CSV.
# population <- pop_raw %>%
#   transmute(msoa21cd = as.character(.data[["geography code"]]),
#             population = as.numeric(.data[["Total: All usual residents"]]))
#
# deprivation <- dep_raw %>%
#   transmute(
#     msoa21cd = as.character(.data[["geography code"]]),
#     total_households = as.numeric(.data[["Total: All households"]]),
#     not_deprived = as.numeric(.data[["Household is not deprived in any dimension"]]),
#     deprivation_rate = if_else(total_households > 0,
#       100 * (total_households - not_deprived) / total_households,
#       NA_real_)
#   ) %>% select(msoa21cd, deprivation_rate)
#
# write_csv(population, "data/population.csv")
# write_csv(deprivation, "data/deprivation.csv")

# ---- join ----
# Expect msoa21cd, population, and msoa21cd, deprivation_rate respectively.
stopifnot(all(c("msoa21cd", "population") %in% names(population)),
          all(c("msoa21cd", "deprivation_rate") %in% names(deprivation)))

population <- population %>%
  transmute(msoa21cd = str_trim(as.character(msoa21cd)),
            population = as.numeric(population))
deprivation <- deprivation %>%
  transmute(msoa21cd = str_trim(as.character(msoa21cd)),
            deprivation_rate = as.numeric(deprivation_rate))
stopifnot(!anyDuplicated(population$msoa21cd),
          !anyDuplicated(deprivation$msoa21cd),
          all(is.na(deprivation$deprivation_rate) |
                between(deprivation$deprivation_rate, 0, 100)))

london_msoa <- london_msoa %>%
  left_join(population, by = "msoa21cd") %>%
  left_join(deprivation, by = "msoa21cd")

sum(is.na(london_msoa$population))
sum(is.na(london_msoa$deprivation_rate))


# ---- rates ----
london_msoa <- london_msoa %>%
  mutate(asb_rate = if_else(population > 0,
                            1000 * asb_count / population, NA_real_),
         area_km2 = as.numeric(st_area(london_msoa)) / 1e6,
         asb_density = asb_count / area_km2)
summary(london_msoa$asb_rate)
summary(london_msoa$deprivation_rate)


# ---- histogram ----
ggplot(st_drop_geometry(london_msoa), aes(x = asb_rate)) +
  geom_histogram(bins = 30, fill = "steelblue", colour = "white") +
  labs(title = "Distribution of reported ASB rates",
       x = "Incidents per 1,000 residents", y = "Number of MSOAs") +
  theme_minimal()


# ---- maps ----
rate_map <- ggplot(london_msoa) +
  geom_sf(aes(fill = asb_rate), colour = "grey80", linewidth = 0.1) +
  scale_fill_viridis_c(name = "ASB per 1,000", na.value = "grey90") +
  annotation_scale(location = "bl") +
  annotation_north_arrow(location = "tr", which_north = "true") +
  labs(title = "Reported antisocial behaviour across London",
       subtitle = paste(min(study_months), "to", max(study_months)),
       caption = "Police data; Census 2021 population; MSOA geography") +
  theme_void()
rate_map

dep_map <- ggplot(london_msoa) +
  geom_sf(aes(fill = deprivation_rate), colour = "grey80", linewidth = 0.1) +
  scale_fill_viridis_c(name = "Deprived households (%)",
                       na.value = "grey90") +
  annotation_scale(location = "bl") +
  annotation_north_arrow(location = "tr", which_north = "true") +
  labs(title = "Household deprivation across London",
       caption = "Census 2021 TS011; MSOA geography") +
  theme_void()
dep_map


# ---- analysis-data ----
# Same complete cases for models and spatial weights.
analysis_msoa <- london_msoa %>%
  filter(is.finite(asb_rate), is.finite(deprivation_rate))
nrow(london_msoa) - nrow(analysis_msoa)
stopifnot(nrow(analysis_msoa) >= 10,
          sd(analysis_msoa$asb_rate) > 0,
          sd(analysis_msoa$deprivation_rate) > 0)
model_data <- st_drop_geometry(analysis_msoa)


# ---- scatter ----
scatter <- ggplot(model_data, aes(x = deprivation_rate, y = asb_rate)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "red") +
  labs(title = "Household deprivation and reported ASB",
       x = "Households deprived in at least one dimension (%)",
       y = "ASB incidents per 1,000 residents") +
  theme_minimal()
scatter

cor.test(model_data$deprivation_rate, model_data$asb_rate,
         method = "spearman", exact = FALSE)


# ---- weights ----
# Queen contiguity: adjacent edge or corner.
nb <- poly2nb(analysis_msoa, queen = TRUE)
summary(nb)
sum(card(nb) == 0)
w <- nb2listw(nb, style = "W", zero.policy = TRUE)
plot(st_geometry(analysis_msoa), border = "grey80")
plot(nb, st_coordinates(st_point_on_surface(st_geometry(analysis_msoa))),
     add = TRUE, col = "steelblue")


# ---- moran ----
set.seed(2026)
moran.mc(analysis_msoa$asb_rate, w, nsim = 999,
         alternative = "two.sided", zero.policy = TRUE)
moran.plot(analysis_msoa$asb_rate, w, zero.policy = TRUE,
           xlab = "ASB rate", ylab = "Neighbouring rate")


# ---- ols ----
ols <- lm(asb_rate ~ deprivation_rate, data = model_data)
summary(ols)


# ---- diagnostics ----
par(mfrow = c(2, 2))
plot(ols)
par(mfrow = c(1, 1))
lmtest::bptest(ols)
# Shapiro-Wilk requires 3–5000 observations.
if (nobs(ols) >= 3 && nobs(ols) <= 5000) {
  print(shapiro.test(residuals(ols)))
}


# ---- residuals ----
stopifnot(nobs(ols) == nrow(analysis_msoa))
analysis_msoa$residual <- residuals(ols)
lm.morantest(ols, w, zero.policy = TRUE, alternative = "two.sided")
ggplot(analysis_msoa) +
  geom_sf(aes(fill = residual), colour = NA) +
  scale_fill_gradient2(low = "royalblue", mid = "white",
                       high = "firebrick", midpoint = 0) +
  labs(title = "Spatial distribution of OLS residuals",
       fill = "Observed - fitted") +
  theme_void()


# ---- point-pattern ----
# library(spatstat.geom)
# library(spatstat.explore)
# # Use the study polygons, not a bounding box around the points.
# window <- as.owin(st_union(st_geometry(london_msoa)))
# xy <- st_coordinates(asb_london)
# keep <- inside.owin(xy[, 1], xy[, 2], window)
# xy <- xy[keep, , drop = FALSE]
# pp <- ppp(xy[, 1], xy[, 2], window = window)

# ---- kde ----
# # 500 m bandwidth; density in points per square kilometre.
# heat <- density(pp, sigma = 500, edge = TRUE)
# plot(heat * 1e6, main = "KDE of mapped ASB reports per km²")

# ---- quadrat ----
# q <- quadratcount(pp, nx = 10, ny = 10)
# plot(pp, pch = 16, cex = 0.15)
# plot(q, add = TRUE, col = "red")
# # Monte Carlo avoids relying on large expected counts in partial cells.
# quadrat.test(pp, nx = 10, ny = 10, method = "MonteCarlo", nsim = 99)

# ---- ripley ----
# # Large police datasets may be slow. Use a documented uniform random
# # sample for a teaching demonstration; not a full-data result.
# set.seed(2026)
# small_pp <- if (npoints(pp) > 2500) pp[sample.int(npoints(pp), 2500)] else pp
# k <- envelope(small_pp, Kest, nsim = 39, global = TRUE,
#               correction = "isotropic", verbose = FALSE,
#               r = seq(0, 3000, length.out = 61))
# plot(k, main = "Ripley's K and CSR simulation envelope")

# ---- dbscan ----
# xy_all <- st_coordinates(asb_london)
# groups <- dbscan::dbscan(xy_all, eps = 200, minPts = 15)
# cluster_map <- asb_london
# cluster_map$cluster <- factor(groups$cluster)
# table(cluster_map$cluster)
# ggplot() +
#   geom_sf(data = london_msoa, fill = "grey95", colour = "grey80") +
#   geom_sf(data = cluster_map, aes(colour = cluster), size = 0.3) +
#   labs(title = "DBSCAN groups of mapped ASB reports",
#        colour = "Group (0 = noise)") +
#   theme_void()

# ---- local-moran ----
# local <- localmoran(analysis_msoa$asb_rate, w, zero.policy = TRUE)
# z <- as.numeric(scale(analysis_msoa$asb_rate))
# lag_z <- lag.listw(w, z, zero.policy = TRUE)
# # Fifth column is the default two-sided analytical p-value.
# analysis_msoa$local_p <- p.adjust(local[, 5], method = "BH")
# analysis_msoa$local_type <- case_when(
#   card(nb) == 0 ~ "No neighbours",
#   is.na(analysis_msoa$local_p) ~ "Not tested",
#   analysis_msoa$local_p >= 0.05 ~ "Not significant",
#   z > 0 & lag_z > 0 ~ "High-high",
#   z < 0 & lag_z < 0 ~ "Low-low",
#   z > 0 & lag_z < 0 ~ "High-low",
#   z < 0 & lag_z > 0 ~ "Low-high",
#   TRUE ~ "Not significant")
# ggplot(analysis_msoa) +
#   geom_sf(aes(fill = local_type), colour = NA) +
#   scale_fill_manual(values = c("High-high" = "firebrick",
#     "Low-low" = "royalblue", "High-low" = "orange",
#     "Low-high" = "skyblue", "Not significant" = "grey85",
#     "No neighbours" = "grey45", "Not tested" = "grey60")) +
#   labs(title = "Local Moran's I (BH-adjusted p < 0.05)", fill = "Type") +
#   theme_void()

# ---- gi ----
# wg <- nb2listw(include.self(nb), style = "B", zero.policy = TRUE)
# analysis_msoa$gi_z <- as.numeric(localG(analysis_msoa$asb_rate, wg,
#                                        zero.policy = TRUE))
# analysis_msoa$gi_p <- p.adjust(2 * pnorm(-abs(analysis_msoa$gi_z)),
#                                 method = "BH")
# analysis_msoa$hotspot <- case_when(
#   card(nb) == 0 ~ "No neighbours",
#   analysis_msoa$gi_p < 0.05 & analysis_msoa$gi_z > 0 ~ "Hot spot",
#   analysis_msoa$gi_p < 0.05 & analysis_msoa$gi_z < 0 ~ "Cold spot",
#   TRUE ~ "Not significant")
# ggplot(analysis_msoa) +
#   geom_sf(aes(fill = hotspot), colour = NA) +
#   scale_fill_manual(values = c("Hot spot" = "firebrick",
#     "Cold spot" = "royalblue", "Not significant" = "grey85",
#     "No neighbours" = "grey45")) +
#   labs(title = "Gi* (normal approximation, BH adjusted)", fill = "Cluster") +
#   theme_void()

# ---- spatial-models ----
# lag_model <- spatialreg::lagsarlm(asb_rate ~ deprivation_rate,
#   data = model_data, listw = w, zero.policy = TRUE)
# error_model <- spatialreg::errorsarlm(asb_rate ~ deprivation_rate,
#   data = model_data, listw = w, zero.policy = TRUE)
# summary(lag_model)
# summary(error_model)
# AIC(ols, lag_model, error_model)
# spatialreg::impacts(lag_model, listw = w)

# ---- gwr ----
# gwr_points <- st_point_on_surface(analysis_msoa)
# bw <- GWmodel::bw.gwr(asb_rate ~ deprivation_rate, data = gwr_points,
#   approach = "CV", kernel = "bisquare", adaptive = TRUE)
# gwr <- GWmodel::gwr.basic(asb_rate ~ deprivation_rate, data = gwr_points,
#   bw = bw, kernel = "bisquare", adaptive = TRUE)
# print(gwr)
# local_fit <- st_as_sf(gwr$SDF)
# idx <- st_nearest_feature(gwr_points, local_fit)
# analysis_msoa$local_slope <- local_fit$deprivation_rate[idx]
# ggplot(analysis_msoa) +
#   geom_sf(aes(fill = local_slope), colour = NA) +
#   scale_fill_gradient2(low = "royalblue", mid = "white",
#                        high = "firebrick") +
#   labs(title = "Local deprivation coefficients (GWR)", fill = "Slope") +
#   theme_void()

# ---- save ----
dir.create("outputs", showWarnings = FALSE)
ggsave("outputs/asb_rate_map.png", rate_map, width = 8, height = 6, dpi = 300)
ggsave("outputs/deprivation_map.png", dep_map, width = 8, height = 6, dpi = 300)
ggsave("outputs/asb_deprivation_scatter.png", scatter,
       width = 8, height = 6, dpi = 300)
write_csv(st_drop_geometry(london_msoa), "outputs/asb_msoa_results.csv")
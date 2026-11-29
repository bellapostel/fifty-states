###############################################################################
# Set up redistricting simulation for `RI_leg_2020`
# © ALARM Project, November 2026
###############################################################################
cli_process_start("Creating {.cls redist_map} object for {.pkg RI_leg_2020}")

# TODO any pre-computation (usually not necessary)

map_ssd <- redist_map(ri_shp, pop_tol = 0.05,
    existing_plan = ssd_2020, adj = ri_shp$adj)

map_shd <- redist_map(ri_shp, pop_tol = 0.05,
    existing_plan = shd_2020, adj = ri_shp$adj)

# Creates county_muni column to
map_ssd <- map_ssd |>
mutate(county_muni = if_else(is.na(muni), county, str_c(county, muni)))

# Creates county_muni column to
map_shd <- map_shd |>
  mutate(county_muni = if_else(is.na(muni), county, str_c(county, muni)))

# TODO any filtering, cores, merging, etc.
# Add muni splits constraint
constr <- redist_constr(map_ssd) |>
  add_constr_splits(strength = 0.5, admin = county_muni)

constr_shd <- redist_constr(map_shd) |>
  add_constr_polsby(strength = 2, perim_df = NULL)

# TODO remove if not necessary. Adjust pop_muni as needed to balance county/muni splits
# make pseudo counties with default settings
map_ssd <- map_ssd |>
    mutate(pseudo_county = pick_county_muni(map_ssd, counties = county, munis = muni,
                                            pop_muni = get_target(map_ssd)))
map_shd <- map_shd |>
    mutate(pseudo_county = pick_county_muni(map_shd, counties = county, munis = muni,
                                            pop_muni = get_target(map_shd)))
# IF MERGING CORES OR OTHER UNITS:
# make a new `map_cores` object that is merged & used for simulating. You can set `drop_geom=TRUE` for this.

# Add an analysis name attribute
attr(map_ssd, "analysis_name") <- "RI_SSD_2020"
attr(map_shd, "analysis_name") <- "RI_SHD_2020"

# Output the redist_map object. Do not edit this path.
write_rds(map_ssd, "data-out/RI_2020/RI_leg_2020_map_ssd.rds", compress = "xz")
write_rds(map_shd, "data-out/RI_2020/RI_leg_2020_map_shd.rds", compress = "xz")
cli_process_done()

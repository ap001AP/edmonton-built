# _targets.R
# Pipeline definition for edmonton-built. Run with targets::tar_make()
# and inspect with targets::tar_visnetwork(). Raw downloads are tracked
# as files, so downstream steps rerun only when a download changes.
# Downloads refresh on age: permits weekly; property address points,
# neighbourhood boundaries, AESO load and streetlights every 30 days.
# Run from a clean session with targets::tar_make(callr_function = NULL)
# so the 3D render can open its window. Force a refresh with
# targets::tar_invalidate(name). sf is loaded for every target so that
# sf objects read back from the store subset correctly.

library(targets)

tar_option_set(packages = "sf")
tar_source("R")

neighbourhoods_id <- "65fr-66s6"

list(
  tar_target(
    permits_raw,
    fetch_permits(),
    format = "file",
    cue = tarchetypes::tar_cue_age(permits_raw, as.difftime(7, units = "days"))
  ),
  tar_target(permits, clean_permits(permits_raw)),
  
  tar_target(
    properties_raw,
    fetch_properties(),
    format = "file",
    cue = tarchetypes::tar_cue_age(properties_raw, as.difftime(30, units = "days"))
  ),
  tar_target(property_points, read_property_points(properties_raw)),
  
  tar_target(
    neighbourhoods_raw,
    fetch_neighbourhoods(neighbourhoods_id),
    format = "file",
    cue = tarchetypes::tar_cue_age(neighbourhoods_raw, as.difftime(30, units = "days"))
  ),
  tar_target(neighbourhoods, read_neighbourhoods(neighbourhoods_raw)),
  tar_target(outline, city_outline(neighbourhoods)),
  
  tar_target(permits_geocoded, geocode_permits(permits, property_points)),
  tar_target(permits_located, locate_permits(permits_geocoded, neighbourhoods)),
  
  tar_target(permit_map_anim, anim_permit_map(permits_located, outline), format = "file"),
  
  tar_target(hexes, hex_grid(outline)),
  tar_target(
    hex_units,
    units_by_hex(permits_located, hexes, end_month = last_complete_month(permits_located$issue_date))
  ),
  tar_target(growing_up_render, render_growing_up(hex_units), format = "file"),
  
  tar_target(lag_data, lag_cohort(permits)),
  tar_target(lag_fit, fit_lag(lag_data)),
  tar_target(lag_curves, tidy_lag(lag_fit)),
  tar_target(lag_medians_table, lag_medians(lag_fit)),
  tar_target(permit_lag_chart, save_permit_lag(lag_curves, lag_medians_table), format = "file"),
  
  tar_target(
    aeso_raw,
    fetch_aeso_load(),
    format = "file",
    cue = tarchetypes::tar_cue_age(aeso_raw, as.difftime(30, units = "days"))
  ),
  tar_target(edmonton_load, read_load_files(aeso_raw, area = 60)),
  
  tar_target(
    streetlights_raw,
    fetch_streetlights(),
    format = "file",
    cue = tarchetypes::tar_cue_age(streetlights_raw, as.difftime(30, units = "days"))
  ),
  tar_target(streetlights, clean_streetlights(streetlights_raw)),
  
  tar_target(units_by_year, yearly_units(permits)),
  tar_target(load_by_year, yearly_load(edmonton_load)),
  tar_target(growth_vs_load_chart, save_growth_vs_load(units_by_year, load_by_year), format = "file")
)
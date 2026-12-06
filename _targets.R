# _targets.R
# Pipeline definition for edmonton-built. Run with targets::tar_make()
# and inspect with targets::tar_visnetwork(). Raw downloads are tracked
# as files, so downstream steps rerun only when a download changes.
# Downloads refresh on age: permits weekly, neighbourhood boundaries
# every 30 days. Force a refresh with targets::tar_invalidate(name).

library(targets)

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
    neighbourhoods_raw,
    fetch_neighbourhoods(neighbourhoods_id),
    format = "file",
    cue = tarchetypes::tar_cue_age(neighbourhoods_raw, as.difftime(30, units = "days"))
  ),
  tar_target(neighbourhoods, read_neighbourhoods(neighbourhoods_raw)),
  tar_target(outline, city_outline(neighbourhoods)),
  
  tar_target(permits_located, locate_permits(permits, neighbourhoods))
)
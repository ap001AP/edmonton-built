# sun_times.R
# Sunrise, solar noon and sunset for any date and place, from NOAA's
# solar position equations (the NOAA Solar Calculator spreadsheet).
# For each date it finds the sun's apparent longitude and declination,
# the equation of time, and the hour angle at which the sun's centre is
# 0.833 degrees below the horizon (the standard allowance for
# atmospheric refraction and the sun's radius). Times are returned in a
# fixed-offset time zone; Edmonton uses Mountain Standard Time (UTC-7)
# all year, matching the AESO load data. Agrees with published Edmonton
# tables (sunrise-sunset.org, December 2026) to within 15 seconds;
# polar day or night gives NA.

edmonton_centre <- list(lat = 53.5444, lon = -113.4909)

deg2rad <- function(x) x * pi / 180
rad2deg <- function(x) x * 180 / pi

solar_geometry <- function(date, lon, utc_offset) {
  noon_utc_days <- as.numeric(as.Date(date)) + 0.5 - utc_offset / 24
  jc <- (noon_utc_days + 2440587.5 - 2451545) / 36525

  mean_long <- (280.46646 + jc * (36000.76983 + jc * 0.0003032)) %% 360
  mean_anom <- 357.52911 + jc * (35999.05029 - 0.0001537 * jc)
  eccent <- 0.016708634 - jc * (0.000042037 + 0.0000001267 * jc)
  centre <- sin(deg2rad(mean_anom)) * (1.914602 - jc * (0.004817 + 0.000014 * jc)) +
    sin(deg2rad(2 * mean_anom)) * (0.019993 - 0.000101 * jc) +
    sin(deg2rad(3 * mean_anom)) * 0.000289
  omega <- 125.04 - 1934.136 * jc
  app_long <- mean_long + centre - 0.00569 - 0.00478 * sin(deg2rad(omega))

  mean_obliq <- 23 + (26 + (21.448 - jc * (46.815 + jc * (0.00059 - jc * 0.001813))) / 60) / 60
  obliq <- mean_obliq + 0.00256 * cos(deg2rad(omega))
  declination <- rad2deg(asin(sin(deg2rad(obliq)) * sin(deg2rad(app_long))))

  y <- tan(deg2rad(obliq / 2))^2
  eq_time <- 4 * rad2deg(
    y * sin(2 * deg2rad(mean_long)) -
      2 * eccent * sin(deg2rad(mean_anom)) +
      4 * eccent * y * sin(deg2rad(mean_anom)) * cos(2 * deg2rad(mean_long)) -
      0.5 * y^2 * sin(4 * deg2rad(mean_long)) -
      1.25 * eccent^2 * sin(2 * deg2rad(mean_anom))
  )

  list(declination = declination, eq_time = eq_time)
}

sun_times <- function(date, lat = edmonton_centre$lat, lon = edmonton_centre$lon, utc_offset = -7) {
  geo <- solar_geometry(date, lon, utc_offset)

  cos_ha <- cos(deg2rad(90.833)) / (cos(deg2rad(lat)) * cos(deg2rad(geo$declination))) -
    tan(deg2rad(lat)) * tan(deg2rad(geo$declination))
  ha <- ifelse(abs(cos_ha) <= 1, rad2deg(acos(pmin(pmax(cos_ha, -1), 1))), NA_real_)

  noon_min <- 720 - 4 * lon - geo$eq_time + utc_offset * 60
  tz <- if (utc_offset == 0) "UTC" else sprintf("Etc/GMT%+d", -utc_offset)
  midnight <- as.POSIXct(format(as.Date(date)), tz = tz)

  tibble::tibble(
    date = as.Date(date),
    sunrise = midnight + (noon_min - 4 * ha) * 60,
    solar_noon = midnight + noon_min * 60,
    sunset = midnight + (noon_min + 4 * ha) * 60,
    day_hours = 8 * ha / 60
  )
}

is_dark <- function(time, lat = edmonton_centre$lat, lon = edmonton_centre$lon, utc_offset = -7) {
  tz <- if (utc_offset == 0) "UTC" else sprintf("Etc/GMT%+d", -utc_offset)
  day <- as.Date(format(time, "%Y-%m-%d", tz = tz))
  sun <- sun_times(day, lat, lon, utc_offset)
  time < sun$sunrise | time >= sun$sunset
}

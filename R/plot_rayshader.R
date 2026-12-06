# plot_rayshader.R
# Chapter 2 render: housing units added per 500 m hexagon as a 3D
# surface. Hexagons are rasterised at 25 m (terra) into a height layer
# whose extent is snapped outward to whole cells, so cells stay exactly
# square in every terra version. Each hexagon becomes a flat-topped
# column whose height is linear in units added. A ggplot texture drawn on the same extent and pixel grid
# colours each column by apartment share, from blue (mostly houses)
# through grey to orange (mostly apartments). rayshader lights the
# surface and writes a still and an orbiting movie. Cells outside the
# hex grid are NA and are not drawn; there is no ground shadow plane, so
# the city's own base is the only surface under the columns. Rendering
# needs an on-screen OpenGL window; in a background R process rgl falls
# back to a null device and rayshader to slow software rendering, so the
# function stops early with instructions instead.

growing_up_palette <- c(low = "#338ced", mid = "#bdbdbd", high = "#e76624")

growing_up_view <- list(theta = -25, phi = 38, zoom = 0.62, windowsize = c(1400, 1100))

snap_extent <- function(extent, res) {
  e <- as.vector(extent)
  terra::ext(
    floor(e[["xmin"]] / res) * res, ceiling(e[["xmax"]] / res) * res,
    floor(e[["ymin"]] / res) * res, ceiling(e[["ymax"]] / res) * res
  )
}

hex_raster <- function(hex_units, field, res = 50) {
  hex_vect <- terra::vect(hex_units)
  extent <- snap_extent(terra::ext(hex_vect), res)
  template <- terra::rast(extent, resolution = res, crs = terra::crs(hex_vect))
  terra::rasterize(hex_vect, template, field = field)
}

hex_texture <- function(hex_units, raster, path) {
  e <- as.vector(terra::ext(raster))
  land <- built_ink$dark$land
  p <- ggplot2::ggplot(hex_units) +
    ggplot2::geom_sf(ggplot2::aes(fill = apartment_share), colour = NA) +
    ggplot2::scale_fill_gradient2(
      low = growing_up_palette[["low"]], mid = growing_up_palette[["mid"]],
      high = growing_up_palette[["high"]], midpoint = 0.5, limits = c(0, 1), na.value = land
    ) +
    ggplot2::coord_sf(xlim = e[1:2], ylim = e[3:4], expand = FALSE, datum = NA) +
    ggplot2::theme_void() +
    ggplot2::theme(
      legend.position = "none",
      plot.margin = ggplot2::margin(0, 0, 0, 0),
      plot.background = ggplot2::element_rect(fill = land, colour = NA)
    )
  
  ragg::agg_png(path, width = terra::ncol(raster), height = terra::nrow(raster), units = "px")
  print(p)
  grDevices::dev.off()
  png::readPNG(path)
}

render_growing_up <- function(hex_units, out_dir = "output", res = 25,
                              max_height = 0.18, orbit_frames = 360, fps = 30,
                              view = growing_up_view) {
  if (isTRUE(rgl::rgl.useNULL())) {
    stop(
      "render_growing_up() needs an on-screen OpenGL window, and this R process has none. ",
      "Run targets::tar_make(callr_function = NULL) from RStudio.",
      call. = FALSE
    )
  }
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  height_layer <- hex_raster(hex_units, "units_total", res)
  heights <- rayshader::raster_to_matrix(height_layer)
  texture <- hex_texture(hex_units, height_layer, file.path(out_dir, "growing_up_texture.png"))
  stopifnot(identical(dim(texture)[1:2], rev(dim(heights))))
  
  zscale <- max(heights, na.rm = TRUE) / (max_height * max(dim(heights)))
  heights_filled <- heights
  heights_filled[is.na(heights_filled)] <- 0
  
  shade <- rayshader::height_shade(heights) |>
    rayshader::add_overlay(texture, alphalayer = 1) |>
    rayshader::add_shadow(rayshader::ray_shade(heights_filled, zscale = zscale, multicore = TRUE), 0.35)
  
  rayshader::plot_3d(
    shade, heights,
    zscale = zscale, solid = TRUE, solidcolor = built_ink$dark$grid,
    shadow = FALSE, background = built_ink$dark$bg,
    windowsize = view$windowsize, theta = view$theta, phi = view$phi, zoom = view$zoom, fov = 0
  )
  
  still <- file.path(out_dir, "growing_up.png")
  rayshader::render_snapshot(
    still, clear = FALSE,
    title_text = "Edmonton, built: where the homes went",
    title_color = built_ink$dark$text, title_bar_color = built_ink$dark$bg, title_size = 28
  )
  
  orbit <- file.path(out_dir, "growing_up_orbit.mp4")
  rayshader::render_movie(
    orbit, type = "orbit", frames = orbit_frames, fps = fps,
    phi = view$phi, zoom = view$zoom, theta = view$theta
  )
  rgl::close3d()
  
  c(still, orbit)
}
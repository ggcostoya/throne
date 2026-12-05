#' Draw the throne logo
#'
#' Draws the hexagonal logo of `throne`: at dawn, a drone flies over a rocky
#' outcrop of the Great Basin desert and captures a thermal image of the ground,
#' where the first ray of sun has warmed a single patch, with the name of the
#' package in front. The logo is drawn with `grid`, so it needs no other
#' package, and can be drawn on the current graphics device or saved as a PNG
#' file.
#'
#' @param file Path of a `.png` file to save the logo to. If `NULL` (the
#'   default), the logo is drawn on the current graphics device.
#' @param height Height of the saved logo, in inches. The width follows from
#'   the shape of the hexagon (`height * sqrt(3) / 2`).
#' @param dpi Resolution of the saved logo, in dots per inch.
#' @param base_family Font family of the package name. By default `"Assistant"`
#'   if it is installed and the graphics device can use system fonts (e.g. the
#'   `ragg` device), otherwise `"sans"`.
#' @param seed Seed of the random variation in the sagebrush and the thermal
#'   image, so that the logo is the same every time it is drawn. The random
#'   number generator of the session is restored afterwards.
#'
#' @return `file`, invisibly, or `NULL` when the logo is drawn on the current
#'   device.
#'
#' @details Gradients and clipping paths need R >= 4.1 and a device that
#'   supports them (e.g. `ragg::agg_png()` or `png(type = "cairo")`). When
#'   `file` is given, `ragg` is used if installed.
#'
#' @md
#' @export
#'
#' @examples
#' # draw the logo on the current device
#' plot_throne_logo()
#'
#' # save it as a PNG file
#' logo <- plot_throne_logo(file = tempfile(fileext = ".png"), height = 2)

## Draw the throne logo ##

plot_throne_logo <- function(file = NULL, height = 5, dpi = 300,
                             base_family = NULL, seed = 7){

  # check arguments
  if(!is.null(file) && !grepl("\\.png$", file, ignore.case = TRUE)){stop("`file` must end in .png")}
  if(!is.numeric(height) || length(height) != 1 || height <= 0){stop("`height` must be a single positive number")}

  # fix the random variation of the logo without changing the session's seed
  old_seed <- if(exists(".Random.seed", envir = globalenv())){get(".Random.seed", envir = globalenv())}else{NULL}
  on.exit(if(is.null(old_seed)){rm(".Random.seed", envir = globalenv())}else{assign(".Random.seed", old_seed, envir = globalenv())},
          add = TRUE)
  set.seed(seed)

  # open a png device when saving to a file
  width <- height * sqrt(3) / 2
  if(!is.null(file)){
    if(requireNamespace("ragg", quietly = TRUE)){
      ragg::agg_png(file, width = width, height = height, units = "in",
                    res = dpi, background = "transparent")
    }else{
      grDevices::png(file, width = width, height = height, units = "in",
                     res = dpi, bg = "transparent", type = "cairo")
    }
    on.exit(grDevices::dev.off(), add = TRUE)
  }
  # use the website font only on devices that can find system fonts (not pdf)
  if(is.null(base_family)){
    base_family <- if(!is.null(file) || device_has_system_fonts()){font_or("Assistant", "sans")}else{"sans"}
  }

  # colours: sky, ground and the magma gradient of thermal images
  magma <- c("#000004", "#1d1147", "#51127c", "#822681", "#b63679",
             "#e65164", "#fb8861", "#fec287", "#fcfdbf")
  ink <- "#14101c"

  # hexagon with its points at the top and bottom, in a -1 to 1 square
  hex <- function(r){
    angle <- (90 + 60 * 0:5) * pi / 180
    list(x = r * cos(angle), y = r * sin(angle))
  }
  outer <- hex(1)
  inner <- hex(0.9)

  # viewport keeping the shape of the hexagon whatever the device size
  grid::grid.newpage()
  dev_w <- grid::convertWidth(grid::unit(1, "npc"), "inches", valueOnly = TRUE)
  dev_h <- grid::convertHeight(grid::unit(1, "npc"), "inches", valueOnly = TRUE)
  logo_h <- min(dev_h, dev_w * 2 / sqrt(3))
  grid::pushViewport(grid::viewport(width = grid::unit(logo_h * sqrt(3) / 2, "inches"),
                                    height = grid::unit(logo_h, "inches"),
                                    xscale = c(-sqrt(3) / 2, sqrt(3) / 2),
                                    yscale = c(-1, 1)))
  vp_points <- grid::convertHeight(grid::unit(1, "npc"), "points", valueOnly = TRUE)
  poly <- function(x, y, ...){grid::grid.polygon(x, y, default.units = "native", ...)}
  line <- function(x, y, ...){grid::grid.lines(x, y, default.units = "native", ...)}

  # black border of the hexagon
  poly(outer$x, outer$y, gp = grid::gpar(fill = ink, col = NA))

  # everything else is clipped to the inside of the hexagon
  clip <- grid::polygonGrob(inner$x, inner$y, default.units = "native")
  grid::pushViewport(grid::viewport(xscale = c(-sqrt(3) / 2, sqrt(3) / 2),
                                    yscale = c(-1, 1), clip = clip))

  # sky: dawn, with the first light rising in the east
  sun <- c(0.8, -0.21)
  sky <- grid::linearGradient(c("#18224f", "#3a3f7d", "#7b5592"),
                              x1 = 0.3, y1 = 1, x2 = 0.6, y2 = 0.3)
  poly(inner$x, inner$y, gp = grid::gpar(fill = sky, col = NA))
  glow <- grid::radialGradient(c("#fff0b3", "#ffb36b", grDevices::adjustcolor("#e65164", 0.75),
                                 grDevices::adjustcolor("#822681", 0.4),
                                 grDevices::adjustcolor("#822681", 0)),
                               stops = c(0, 0.08, 0.28, 0.6, 1), cx1 = 0.5, cy1 = 0.5, r1 = 0,
                               cx2 = 0.5, cy2 = 0.5, r2 = 0.5)
  grid::grid.circle(sun[1], sun[2], r = 0.85, default.units = "native",
                    gp = grid::gpar(fill = glow, col = NA))

  # faint clouds, their undersides catching the first light from the east
  cloud <- function(cx, cy, w){
    u <- seq(-1, 1, length.out = 80)
    bumps <- 0.7 + 0.3 * abs(sin(u * pi * 2.2 + cx * 10))
    top <- 0.22 * w * sqrt(1 - u^2) * bumps
    bottom <- -0.05 * w * sqrt(1 - u^2)
    poly(cx + w * c(u, rev(u)), cy + c(top, rev(bottom)),
         gp = grid::gpar(fill = grDevices::adjustcolor("#a99cc8", 0.22), col = NA))
    poly(cx + w * c(u, rev(u)) * 0.9, cy + c(bottom + 0.03 * w, rev(bottom) - 0.02 * w),
         gp = grid::gpar(fill = grDevices::adjustcolor("#f3a07a", 0.25), col = NA))
  }
  cloud(-0.45, 0.55, 0.3)
  cloud(0.42, 0.7, 0.22)
  cloud(0.5, 0.3, 0.28)
  cloud(-0.5, 0.25, 0.18)

  # distant ranges of the Great Basin, lower to the east where the sun rises
  ridge_x <- seq(-1, 1, length.out = 60)
  fade_east <- 1 - 0.8 * pmax(ridge_x - 0.3, 0)
  far_y <- -0.17 + fade_east * (0.11 + 0.05 * sin(ridge_x * 7) + 0.03 * sin(ridge_x * 19))
  near_y <- -0.19 + fade_east * (0.05 + 0.04 * sin(ridge_x * 5 + 1) + 0.02 * sin(ridge_x * 23))
  poly(c(ridge_x, 1, -1), c(far_y, -1, -1), gp = grid::gpar(fill = "#5b4f86", col = NA))
  poly(c(ridge_x, 1, -1), c(near_y, -1, -1), gp = grid::gpar(fill = "#3f3a62", col = NA))

  # ground: a dark hill, its eastern crest just catching the light
  hill_x <- seq(-1, 1, length.out = 100)
  hill_y <- -0.19 + 0.05 * sin(hill_x * 2.2 + 0.6) - 0.06 * hill_x
  ground <- grid::linearGradient(c("#22261a", "#353b25", "#625636"),
                                 x1 = 0, y1 = 0.5, x2 = 1, y2 = 0.6)
  poly(c(hill_x, 1, -1), c(hill_y, -1, -1), gp = grid::gpar(fill = ground, col = NA))
  lit <- hill_x > 0.1
  rim_alpha <- (hill_x[lit] - 0.1) / 0.9
  grid::grid.segments(hill_x[lit][-sum(lit)], hill_y[lit][-sum(lit)], hill_x[lit][-1], hill_y[lit][-1],
                      default.units = "native",
                      gp = grid::gpar(col = grDevices::rgb(254, 194, 135, rim_alpha[-1] * 255,
                                                       maxColorValue = 255),
                                      lwd = vp_points / 140, lineend = "butt"))

  # rocky outcrop: boulders lit on their eastern face, and sagebrush around them
  boulder <- function(cx, cy, w, h){
    shade_x <- c(-1, -0.85, -0.35, 0.3, 0.85, 1)
    shade_y <- c(0, 0.55, 1, 0.9, 0.45, 0)
    poly(cx + w * shade_x, cy + h * shade_y, gp = grid::gpar(fill = "#4a3f3a", col = "#2a2320",
                                                              lwd = vp_points / 400))
    lit_x <- c(0.05, 0.3, 0.85, 1, 0.05)
    lit_y <- c(0.92, 0.9, 0.45, 0, 0)
    poly(cx + w * lit_x, cy + h * lit_y, gp = grid::gpar(fill = "#8a6f5c", col = NA))
  }
  rocks <- data.frame(x = c(-0.62, -0.68, -0.50, -0.58, -0.72, -0.42, 0.58, 0.66, 0.52, 0.68, -0.15, 0.2),
                      y = c(-0.30, -0.22, -0.34, -0.15, -0.42, -0.27, -0.31, -0.24, -0.40, -0.44, -0.24, -0.22),
                      w = c(0.13, 0.08, 0.07, 0.06, 0.07, 0.04, 0.10, 0.06, 0.05, 0.05, 0.035, 0.03),
                      h = c(0.12, 0.08, 0.06, 0.06, 0.06, 0.04, 0.09, 0.07, 0.04, 0.04, 0.03, 0.025))
  rocks <- rocks[order(-rocks$y), ]
  for(i in seq_len(nrow(rocks))){boulder(rocks$x[i], rocks$y[i], rocks$w[i], rocks$h[i])}

  # sagebrush: small grey-green clumps scattered on the ground, off the image
  shrubs_x <- stats::runif(60, -0.8, 0.8)
  shrubs_y <- stats::runif(60, -0.9, -0.2)
  off_image <- abs(shrubs_x) > 0.52 | shrubs_y < -0.63 | shrubs_y > -0.23
  below_crest <- shrubs_y < stats::approx(hill_x, hill_y, shrubs_x)$y - 0.03
  keep <- off_image & below_crest
  shrubs_x <- shrubs_x[keep]
  shrubs_y <- shrubs_y[keep]
  shrubs_r <- 0.012 + 0.018 * (-0.2 - shrubs_y)
  for(i in order(-shrubs_y)){
    grid::grid.circle(shrubs_x[i] + shrubs_r[i] * c(-0.8, 0, 0.8), shrubs_y[i] + shrubs_r[i] * c(0, 0.5, 0.1),
                      r = shrubs_r[i] * c(0.8, 1, 0.75), default.units = "native",
                      gp = grid::gpar(fill = c("#55604a", "#6f7a5f", "#8b9273"), col = NA))
  }

  # junipers: short trees with a dark, irregular crown lit from the east
  juniper <- function(cx, cy, h){
    grid::grid.rect(cx, cy + h * 0.15, width = h * 0.12, height = h * 0.3, default.units = "native",
                    gp = grid::gpar(fill = "#3a2c22", col = NA))
    crown_x <- cx + h * c(-0.22, 0.18, -0.05, -0.12, 0.12, 0.02)
    crown_y <- cy + h * c(0.45, 0.48, 0.62, 0.8, 0.78, 0.95)
    crown_r <- h * c(0.22, 0.2, 0.24, 0.18, 0.16, 0.1)
    grid::grid.circle(crown_x, crown_y, r = crown_r, default.units = "native",
                      gp = grid::gpar(fill = "#26331f", col = NA))
    grid::grid.circle(crown_x + h * 0.05, crown_y + h * 0.02, r = crown_r * 0.7, default.units = "native",
                      gp = grid::gpar(fill = c("#2f3d27", "#4b5a36", "#36452c", "#2f3d27", "#4b5a36", "#4b5a36"),
                                      col = NA))
  }
  juniper(-0.74, -0.32, 0.22)
  juniper(0.42, -0.2, 0.18)
  juniper(0.7, -0.5, 0.2)
  juniper(0.24, -0.82, 0.24)

  # a bigger outcrop at the front
  front <- data.frame(x = c(-0.28, -0.42, -0.15, -0.36, -0.22, -0.04),
                      y = c(-0.63, -0.68, -0.70, -0.76, -0.80, -0.84),
                      w = c(0.09, 0.10, 0.12, 0.13, 0.16, 0.12),
                      h = c(0.09, 0.10, 0.13, 0.12, 0.15, 0.1))
  for(i in seq_len(nrow(front))){boulder(front$x[i], front$y[i], front$w[i], front$h[i])}

  # fade the landscape behind a light veil, so the image, drone and name stand out
  poly(inner$x, inner$y, gp = grid::gpar(fill = grDevices::adjustcolor("#d8d2ea", 0.07), col = NA))

  # thermal image on the ground: a grid of tiles seen in perspective
  corners <- list(bl = c(-0.48, -0.58), br = c(0.48, -0.58),
                  tr = c(0.36, -0.26), tl = c(-0.36, -0.26))
  n_u <- 16
  n_v <- 9
  u_mid <- (seq_len(n_u) - 0.5) / n_u
  v_mid <- (seq_len(n_v) - 0.5) / n_v
  tiles <- expand.grid(u = seq_len(n_u), v = seq_len(n_v))
  um <- u_mid[tiles$u]
  vm <- v_mid[tiles$v]
  # cold ground still at night temperature, except where the first ray lands
  hot <- c(0.74, 0.5)
  temp <- 0.18 + 0.12 * vm + 0.08 * sin(um * 9) * cos(vm * 7) +
    0.8 * exp(-((um - hot[1])^2 / 0.006 + (vm - hot[2])^2 / 0.03)) +
    stats::rnorm(nrow(tiles), sd = 0.04)
  temp <- pmin(pmax(temp, 0), 1)
  tile_cols <- grDevices::colorRampPalette(magma)(100)[ceiling(temp * 99) + 1]

  # position of a point of the image, from its relative coordinates (bilinear)
  at <- function(u, v){
    bottom <- (1 - u) * corners$bl + u * corners$br
    top <- (1 - u) * corners$tl + u * corners$tr
    return((1 - v) * bottom + v * top)
  }
  tile_x <- tile_y <- numeric(0)
  for(i in seq_len(nrow(tiles))){
    u0 <- (tiles$u[i] - 1) / n_u
    v0 <- (tiles$v[i] - 1) / n_v
    pts <- rbind(at(u0, v0), at(u0 + 1 / n_u, v0), at(u0 + 1 / n_u, v0 + 1 / n_v), at(u0, v0 + 1 / n_v))
    tile_x <- c(tile_x, pts[, 1])
    tile_y <- c(tile_y, pts[, 2])
  }
  drone <- c(0, 0.46)
  size <- 1.35
  camera <- drone + size * c(0, -0.09)
  poly(c(camera[1], corners$bl[1], corners$br[1]), c(camera[2], corners$bl[2], corners$br[2]),
       gp = grid::gpar(fill = grDevices::adjustcolor("white", 0.16), col = NA))
  poly(tile_x, tile_y, id = rep(seq_len(nrow(tiles)), each = 4),
       gp = grid::gpar(fill = tile_cols, col = tile_cols, lwd = 0.5))

  # field of view of the camera, from the drone to the corners of the image
  for(corner in corners){
    line(c(camera[1], corner[1]), c(camera[2], corner[2]),
         gp = grid::gpar(col = grDevices::adjustcolor("white", 0.85), lwd = vp_points / 220))
  }
  frame <- do.call(rbind, corners)
  poly(frame[, 1], frame[, 2], gp = grid::gpar(fill = NA, col = "white", lwd = vp_points / 120,
                                                 linejoin = "round"))

  # first rays of sun: one lands on the warm patch of the image, the others
  # cross the sky. Each ray is a stack of faint wedges of growing width, so its
  # edges fade into the sky
  ray <- function(to, spread, alpha_end){
    direction <- (to - sun) / sqrt(sum((to - sun)^2))
    for(k in 1:5){
      side <- c(-direction[2], direction[1]) * spread * k / 2
      fill <- grid::linearGradient(c(grDevices::adjustcolor("#ffd27f", 0.07),
                                     grDevices::adjustcolor("#ffd27f", alpha_end / 5)),
                                   x1 = 1, y1 = 0.5, x2 = 0, y2 = 0.5)
      poly(c(sun[1], to[1] + side[1], to[1] - side[1]), c(sun[2], to[2] + side[2], to[2] - side[2]),
           gp = grid::gpar(fill = fill, col = NA))
    }
  }
  ray(at(hot[1], hot[2]), spread = 0.035, alpha_end = 0.3)
  ray(c(-0.9, 0.28), spread = 0.05, alpha_end = 0)
  ray(c(-0.9, 0.02), spread = 0.035, alpha_end = 0)

  # drone: rotors, arms, body and camera, drawn around its centre at `size` scale
  at_drone <- function(dx, dy){return(drone + size * c(dx, dy))}
  drone_gp <- grid::gpar(fill = "#55525f", col = "#b9b3c9", lwd = vp_points / 260)
  rotor_angle <- seq(0, 2 * pi, length.out = 60)
  arms <- list(c(-0.25, 0.05), c(0.25, 0.05), c(-0.17, 0.11), c(0.17, 0.11))
  for(arm in arms){
    tip <- at_drone(arm[1], arm[2])
    line(c(drone[1], tip[1]), c(drone[2], tip[2]),
         gp = grid::gpar(col = "#8d889c", lwd = vp_points / 70, lineend = "round"))
    motor <- at_drone(arm[1], arm[2] + 0.012)
    grid::grid.rect(motor[1], motor[2], width = size * 0.025, height = size * 0.03,
                    default.units = "native", gp = drone_gp)
    rotor <- at_drone(arm[1], arm[2] + 0.03)
    poly(rotor[1] + size * 0.085 * cos(rotor_angle), rotor[2] + size * 0.014 * sin(rotor_angle),
         gp = grid::gpar(fill = grDevices::adjustcolor("white", 0.6), col = "#b9b3c9",
                         lwd = vp_points / 300))
  }
  grid::grid.roundrect(drone[1], drone[2], width = size * 0.2, height = size * 0.085,
                       default.units = "native", r = grid::unit(0.3, "snpc"), gp = drone_gp)
  stripe <- at_drone(0, 0.015)
  grid::grid.roundrect(stripe[1], stripe[2], width = size * 0.13, height = size * 0.02,
                       default.units = "native", r = grid::unit(0.5, "snpc"),
                       gp = grid::gpar(fill = "#6c6c78", col = NA))
  lens <- at_drone(0, -0.065)
  grid::grid.circle(lens[1], lens[2], r = size * 0.03, default.units = "native", gp = drone_gp)
  grid::grid.circle(lens[1], lens[2] - size * 0.005, r = size * 0.014, default.units = "native",
                    gp = grid::gpar(fill = magma[6], col = ink, lwd = vp_points / 400))

  # package name in front: a soft shadow cast down and to the left (the sun is
  # in the east), a thin white outline and black letters on top
  font_size <- vp_points * 0.25
  name <- function(dx, dy, col){
    grid::grid.text("throne", x = grid::unit(0, "native") + grid::unit(dx, "points"),
                    y = grid::unit(0.02, "native") + grid::unit(dy, "points"),
                    gp = grid::gpar(fontsize = font_size, fontfamily = base_family,
                                    fontface = "bold", col = col))
  }
  ring <- seq(0, 2 * pi, length.out = 25)
  shadow <- c(-0.05, -0.07) * font_size
  for(blur in c(0.1, 0.07, 0.04)){
    for(a in ring){
      name(shadow[1] + blur * font_size * cos(a), shadow[2] + blur * font_size * sin(a),
           grDevices::adjustcolor("#07061a", 0.05))
    }
  }
  outline <- font_size * 0.022
  for(a in ring){name(outline * cos(a), outline * sin(a), "white")}
  name(0, 0, ink)

  # inner edge of the border
  grid::popViewport()
  poly(inner$x, inner$y, gp = grid::gpar(fill = NA, col = ink, lwd = vp_points / 150))
  grid::popViewport()

  return(invisible(file))
}

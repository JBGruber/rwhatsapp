# Build the rwhatsapp hex logo with ggplot2.
#
# Merges two drafts: the ggplot-style double tick (v2_3) drawn inside the
# green outgoing-message bubble on the WhatsApp chat background (v2_2).
#
# All geometry is given in the 2521 x 2911 pixel space of the original SVG
# drafts (origin top-left, y pointing down) and flipped once when plotting.
#
# Run from the package root: Rscript man/figures/logo.R
#
# Writes man/figures/logo.svg with the text converted to outlines (no font
# needed to display it) and no transparency. Needs inkscape on the PATH.
#
# For the sticker printer: Rscript man/figures/logo.R --print
# also writes logo-print.svg to the working directory, where every colour has a
# CMYK value for U.S. Web Coated (SWOP) v2. Needs transicc (lcms2). Point the
# env var SWOP_ICC at Adobe's USWebCoatedSWOP.icc; if it is not set,
# Ghostscript's SWOP profile is used as a close stand-in.

library(ggplot2)
library(ggtext)

# ---- canvas & unit helpers ---------------------------------------------------
W <- 2521
H <- 2911
dev_w <- W / 500 # inches; device keeps the canvas aspect ratio
dev_h <- H / 500
fy <- function(y) H - y # svg y -> plot y
in_per_unit <- dev_w / W
lw <- function(u) u * in_per_unit * 96 / .pt # canvas units -> linewidth
fs <- function(u) u * in_per_unit * 72.27 / .pt # canvas units -> text size
ps <- function(r) 2 * r * in_per_unit * 72.27 / (0.75 * .pt) # radius -> point size

font <- "JetBrainsMono Nerd Font"

col <- list(
  frame = "#25D366",
  chat = "#EFE7DD",
  bubble = "#D9FDD3",
  grid = "#555454",
  tick = "#53BDEB",
  green = "#25D366",
  text = "#161623",
  shadow = "#0B141A"
)

# print does not like transparency: mix the colours beforehand
blend <- function(fg, bg, alpha) {
  m <- alpha * grDevices::col2rgb(fg) + (1 - alpha) * grDevices::col2rgb(bg)
  grDevices::rgb(t(round(m)), maxColorValue = 255)
}

# ---- shapes ------------------------------------------------------------------
hex <- function(r_x, r_y, cx = W / 2, cy = H / 2) {
  # pointy-top hexagon, given half-width and half-height
  data.frame(
    x = cx + c(0, r_x, r_x, 0, -r_x, -r_x),
    y = cy + c(-r_y, -r_y / 2, r_y / 2, r_y, r_y / 2, -r_y / 2)
  )
}
outer_hex <- hex(W / 2, H / 2)
inner_hex <- hex(1160, 1339.5) # matches the drafts' 100px border

in_hex <- function(x, y, h = inner_hex) {
  # point-in-convex-polygon (vertices in order)
  n <- nrow(h)
  s <- vapply(
    seq_len(n),
    function(i) {
      j <- i %% n + 1
      (h$x[j] - h$x[i]) * (y - h$y[i]) - (h$y[j] - h$y[i]) * (x - h$x[i])
    },
    numeric(length(x))
  )
  if (is.null(dim(s))) {
    s <- matrix(s, nrow = 1)
  }
  apply(s, 1, function(r) all(r >= 0) || all(r <= 0))
}

arc <- function(cx, cy, r, from, to, n = 30) {
  a <- seq(from, to, length.out = n) * pi / 180
  data.frame(x = cx + r * cos(a), y = cy + r * sin(a))
}

# WhatsApp outgoing bubble: rounded rectangle, square top-right corner with a
# small tail sticking out to the right
bubble <- function(x0, y0, x1, y1, r = 90, tail = 70) {
  rbind(
    data.frame(x = c(x1 - 1, x1 + tail, x1), y = c(y0, y0, y0 + tail * 1.25)),
    arc(x1 - r, y1 - r, r, 0, 90),
    arc(x0 + r, y1 - r, r, 90, 180),
    arc(x0 + r, y0 + r, r, 180, 270)
  )
}

circle <- function(cx, cy, r, n = 60) arc(cx, cy, r, 0, 360, n)

flip <- function(d) transform(d, y = fy(y))

# ---- layout ------------------------------------------------------------------
bx <- c(430, 2050) # bubble x-range
by <- c(640, 1940) # bubble y-range
pad <- 55 # gridlines stop this far from the bubble edge
bub <- bubble(bx[1], by[1], bx[2], by[2])
shadow <- transform(bub, y = y + 16)

# chat wallpaper dots, as in the v2_2 draft
dots <- rbind(
  transform(
    expand.grid(x = seq(20, W, 90), y = seq(20, H, 90)),
    s = ps(7),
    colour = blend(col$frame, col$chat, .05)
  ),
  transform(
    expand.grid(x = seq(65, W, 90), y = seq(65, H, 90)),
    s = ps(5),
    colour = blend(col$frame, col$chat, .04)
  )
)
dots <- dots[in_hex(dots$x, dots$y), ]

# theme_grey-style grid: major lines thick, minor lines thin
gx <- seq(bx[1] + pad, bx[2] - pad, length.out = 9)
gy <- seq(by[1] + pad, by[2] - pad, length.out = 7)
grid_v <- data.frame(
  x = gx,
  xend = gx,
  y = by[1] + pad,
  yend = by[2] - pad,
  major = seq_along(gx) %% 2 == 1
)
grid_h <- data.frame(
  x = bx[1] + pad,
  xend = bx[2] - pad,
  y = gy,
  yend = gy,
  major = seq_along(gy) %% 2 == 1
)
grid <- rbind(grid_v, grid_h)
grid <- grid[
  !(grid$x == grid$xend & grid$x %in% range(gx)) &
    !(grid$y == grid$yend & grid$y %in% range(gy)),
]

# the double tick as a line chart (from v2_3, shifted to the bubble centre)
dx <- (mean(bx) - 1275)
dy <- (mean(by) - 1320) + 50
ticks <- data.frame(
  tick = rep(1:2, each = 3),
  x = c(700, 940, 1430, 1180, 1360, 1850) + dx,
  y = c(1330, 1600, 1040, 1330, 1600, 1040) + dy
)

label <- paste0(
  "<span style='color:",
  col$green,
  "'>r</span>",
  "<span style='color:",
  col$text,
  "'>whatsapp</span>"
)

# ---- plot --------------------------------------------------------------------
p <- ggplot() +
  geom_polygon(aes(x, y), flip(outer_hex), fill = col$frame) +
  geom_polygon(aes(x, y), flip(inner_hex), fill = col$chat) +
  geom_point(
    aes(x, y, size = s, colour = colour),
    flip(dots),
    shape = 16,
    stroke = 0
  ) +
  scale_size_identity() +
  scale_colour_identity() +
  geom_polygon(aes(x, y), flip(shadow), fill = blend(col$shadow, col$chat, .12)) +
  geom_polygon(aes(x, y), flip(bub), fill = col$bubble) +
  geom_segment(
    aes(
      x,
      fy(y),
      xend = xend,
      yend = fy(yend),
      linewidth = ifelse(major, lw(4), lw(2))
    ),
    grid,
    colour = col$grid
  ) +
  scale_linewidth_identity() +
  geom_path(
    aes(x, fy(y), group = tick),
    ticks,
    colour = col$tick,
    linewidth = lw(58),
    lineend = "round",
    linejoin = "round"
  ) +
  lapply(seq_len(nrow(ticks)), function(i) {
    list(
      geom_polygon(
        aes(x, y),
        flip(circle(ticks$x[i], ticks$y[i], 67)),
        fill = col$bubble
      ),
      geom_polygon(
        aes(x, y),
        flip(circle(ticks$x[i], ticks$y[i], 58)),
        fill = col$tick
      )
    )
  }) +
  geom_richtext(
    aes(x = W / 2, y = fy(2200), label = label),
    family = font,
    fontface = "bold",
    size = fs(262),
    fill = NA,
    label.colour = NA,
    vjust = 0.5
  ) +
  coord_fixed(xlim = c(0, W), ylim = c(0, H), expand = FALSE) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = NA, colour = NA),
    plot.margin = margin(0, 0, 0, 0)
  )

out <- "man/figures/logo.svg"
# `Rscript man/figures/logo.R --print` additionally writes a CMYK copy for the
# sticker printer. It is not meant to be committed: browsers cannot display it.
print_out <- if ("--print" %in% commandArgs(TRUE)) "logo-print.svg"

# ---- 1. raw svg from ggplot ----------------------------------------------------
raw <- tempfile(fileext = ".svg")
ggsave(
  raw,
  p,
  device = svglite::svglite,
  width = dev_w,
  height = dev_h,
  bg = "transparent"
)

# svglite occasionally prints numbers with hundreds of digits (e.g. 0 as
# "0.0000...") which some viewers choke on: cut everything to 2 decimals
svg <- readLines(raw, warn = FALSE)
svg <- gsub("(\\d+\\.\\d{2})\\d+", "\\1", svg)
writeLines(svg, raw)

# ---- 2. text to outlines ---------------------------------------------------------
outlined <- tempfile(fileext = ".svg")
status <- system2(
  "inkscape",
  c(raw, "--export-text-to-path", "--export-plain-svg",
    paste0("--export-filename=", outlined)),
  stdout = FALSE, stderr = FALSE
)
if (status != 0 || !file.exists(outlined)) stop("inkscape failed")
svg <- paste(readLines(outlined, warn = FALSE), collapse = "\n")
if (grepl("<text", svg, fixed = TRUE)) stop("text was not converted to paths")

# the outlined glyphs are <path>s now, and svglite's stylesheet gives every
# path a black stroke by default: switch it off for them
svg <- gsub(
  "font-family:[^;\"]*;?",
  "stroke:none;",
  svg
)
writeLines(svg, out)
message("written: ", out)

# ---- 3. CMYK copy for print (U.S. Web Coated SWOP v2) ------------------------
write_print_svg <- function(svg, file) {
  icc <- Sys.getenv("SWOP_ICC", "/usr/share/ghostscript/iccprofiles/default_cmyk.icc")
  if (!nzchar(Sys.getenv("SWOP_ICC"))) {
    message("SWOP_ICC not set, using Ghostscript's SWOP profile: ", icc)
  }
  srgb <- "/usr/share/ghostscript/iccprofiles/srgb.icc"

  hex_cols <- unique(toupper(regmatches(svg, gregexpr("#[0-9A-Fa-f]{6}\\b", svg))[[1]]))
  rgb_in <- apply(t(grDevices::col2rgb(hex_cols)), 1, paste, collapse = " ")
  cmyk <- system2(
    "transicc",
    c("-i", srgb, "-o", icc, "-t", "1", "-n"),
    input = rgb_in, stdout = TRUE, stderr = FALSE
  )
  cmyk <- utils::tail(cmyk, length(hex_cols)) # drop the banner
  cmyk <- lapply(strsplit(trimws(cmyk), "\\s+"), function(v) as.numeric(v) / 100)
  stopifnot(length(cmyk) == length(hex_cols), all(lengths(cmyk) == 4))

  # SVG 1.1 syntax for device colours: "#rrggbb icc-color(profile, c, m, y, k)".
  # Print tools (Inkscape, Illustrator, RIPs) read it; browsers do not, which is
  # why this copy is kept apart from logo.svg
  for (i in seq_along(hex_cols)) {
    paint <- sprintf(
      "%s icc-color(SWOP, %s)",
      hex_cols[i], paste(format(round(cmyk[[i]], 4), nsmall = 4), collapse = ", ")
    )
    svg <- gsub(hex_cols[i], paint, svg, ignore.case = TRUE)
  }
  svg <- sub(
    "<svg\\b",
    "<svg xmlns:xlink=\"http://www.w3.org/1999/xlink\"",
    svg
  )
  svg <- sub(
    "(<svg\\b[^>]*>)",
    sprintf(
      "\\1\n  <defs><color-profile name=\"SWOP\" xlink:href=\"%s\" rendering-intent=\"relative-colorimetric\"/></defs>",
      basename(icc)
    ),
    svg
  )
  writeLines(svg, file)
  message("written: ", file)

  cmyk_tab <- data.frame(
    rgb = hex_cols,
    cmyk = vapply(cmyk, function(v) paste(round(v * 100), collapse = "/"), "")
  )
  print(cmyk_tab, row.names = FALSE)
}

if (!is.null(print_out)) write_print_svg(svg, print_out)

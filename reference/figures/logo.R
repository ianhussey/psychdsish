# This script draws man/figures/logo.png; run from the package root. The name
# is set in Funnel Sans SemiBold, an open font. If it isn't installed,
# systemfonts downloads it from Google Fonts for the session.
#
# A place setting: a plate between a fork and a spoon. It is the "dish" that
# can be heard in psych-DS-ish, and, like the project skeleton that the package
# creates, it has a fixed place for everything and is laid out before anything
# is served. The picture is a redrawing of the package's first logo,
# man/figures/logo_orig.png, and keeps its layout and colors.

navy <- "#04243c"
border <- "#ebaf28"
china <- "#f9f4ef"
steel <- "#979797"

pts <- function(x, y) paste(sprintf("%.1f,%.1f", x, y), collapse = " ")
hexs <- pts(
  c(260, 520, 520, 260, 0, 0),
  c(0, 150, 450, 600, 450, 150)
)

# The plate's rim and well are the same china. The well is set off by a ring
# in which the background shows.
plate <- sprintf(
  paste(
    '<circle cx="260" cy="222" r="113" fill="%s"/>',
    '<circle cx="260" cy="222" r="79" fill="none" stroke="%s"',
    'stroke-width="9"/>'
  ),
  china,
  navy
)

# The fork and the spoon are drawn around x = 0, with their tops at y = 0.
# Their handles are alike: narrow at the neck, wider and round at the end.
cutlery <- function(x, d) {
  sprintf(
    '<path transform="translate(%g,128)" fill="%s" d="%s"/>',
    x,
    steel,
    d
  )
}

fork <- cutlery(
  124,
  paste(
    # the tines, from left to right, with round tips and round gaps
    "M -18.6,3.1 A 3.1,3.1 0 0 1 -12.4,3.1 L -11.6,38.5",
    "A 3.8,3.8 0 0 0 -4,38.5 L -3.1,3.1 A 3.1,3.1 0 0 1 3.1,3.1 L 4,38.5",
    "A 3.8,3.8 0 0 0 11.6,38.5 L 12.4,3.1 A 3.1,3.1 0 0 1 18.6,3.1",
    # the shoulder and the handle, down the right side and up the left one
    "L 20.6,40 C 20.6,57 5,58 5,70 L 10.4,184",
    "A 10.4,10.4 0 0 1 -10.4,184 L -5,70 C -5,58 -20.6,57 -20.6,40 Z"
  )
)

spoon <- cutlery(
  396,
  paste(
    "M 0,0 C 13,0 21.8,15 21.8,33 C 21.8,58 4.8,61 4.8,71 L 10.4,184",
    "A 10.4,10.4 0 0 1 -10.4,184 L -4.8,71 C -4.8,61 -21.8,58 -21.8,33",
    "C -21.8,15 -13,0 0,0 Z"
  )
)

# The name is drawn as outlines rather than as text, so rsvg doesn't need to
# find the font. `size` is the font size. `tracking` is the space added after
# each letter; it is negative because the first logo was set tightly. The ink
# is centered on x = 260 and stands on the line y = 423.
size <- 88
tracking <- -2.2
baseline <- 423

systemfonts::require_font("Funnel Sans", verbose = FALSE)
font <- systemfonts::font_info("Funnel Sans", weight = "semibold")
stopifnot(
  "Funnel Sans SemiBold not found" = font$name == "FunnelSans-SemiBold"
)

# Measured at 1000 units to the em, because the metrics are whole pixels
glyphs <- systemfonts::glyph_info(
  "psychdsish",
  path = font$path,
  index = font$index,
  size = 1000
)
left <- cumsum(c(0, head(glyphs$x_advance, -1) * size / 1000 + tracking))

letters_xy <- Map(
  function(index, left) {
    outline <- systemfonts::glyph_outline(
      index,
      path = font$path,
      index = font$index,
      size = 1000
    )
    data.frame(
      contour = outline$contour,
      x = left + outline$x * size / 1000,
      y = baseline - outline$y * size / 1000
    )
  },
  glyphs$index,
  left
)
shift <- 260 - mean(range(unlist(lapply(letters_xy, `[[`, "x"))))

name <- vapply(
  letters_xy,
  function(letter) {
    contours <- split(letter, letter$contour)
    d <- vapply(
      contours,
      function(p) paste("M", pts(p$x + shift, p$y), "Z"),
      character(1)
    )
    sprintf('<path fill="%s" d="%s"/>', china, paste(d, collapse = " "))
  },
  character(1)
)

svg <- c(
  paste(
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 520 600"',
    'width="520" height="600">'
  ),
  "<defs>",
  sprintf('<clipPath id="hex"><polygon points="%s"/></clipPath>', hexs),
  "</defs>",
  '<g clip-path="url(#hex)">',
  sprintf('<rect width="520" height="600" fill="%s"/>', navy),
  plate,
  fork,
  spoon,
  name,
  # the clip hides the outer half of the stroke and keeps the corners sharp
  sprintf(
    '<polygon points="%s" fill="none" stroke="%s" stroke-width="42"/>',
    hexs,
    border
  ),
  "</g>",
  "</svg>"
)

# Write logo to disk: logo.png at the size of usethis::use_logo(), which ships
# with the package, and logo-large.png for print, which .Rbuildignore keeps out
svg_path <- tempfile(fileext = ".svg")
writeLines(svg, svg_path)
rsvg::rsvg_png(svg_path, "man/figures/logo.png", width = 240)
rsvg::rsvg_png(svg_path, "man/figures/logo-large.png", width = 1040)

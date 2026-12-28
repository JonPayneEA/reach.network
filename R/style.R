# ============================================================ #
# Tool:         style
# Description:  What each colour means in this package's charts, on top of the Flode chart style
# Flode Module: reach.network
# Author:       Jonathan Payne
# Created:      2026-12-28
# Tier:         3
# Inputs:       Names of roles
# Outputs:      Colours
# Dependencies: reach.viz, grDevices
# ============================================================ #

# The colours come from reach.viz, and no other file here holds one: a test checks that. These
# are functions, not constants, so a change there needs no rebuild here.

.type_colours <- function() {
  flood <- reach.viz::flood_colours()
  group <- reach.viz::flood_palette()
  c(
    gauge_flow   = flood[["alternative"]],
    gauge_stage  = flood[["alternative"]],
    gauge_rain   = flood[["rain"]],
    gauge_unsnap = flood[["reference"]],
    confluence   = flood[["soft"]],
    headwater    = group[["green"]],
    outlet       = group[["purple"]],
    other        = flood[["reference"]]
  )
}

# A pale fill of the same colour. It is mixed with the page and not see-through, so the rivers
# under a box do not show.
.type_fills <- function(share = 0.14) {
  mix <- function(col) {
    page <- grDevices::col2rgb(reach.viz::flood_colours("paper"))
    m <- share * grDevices::col2rgb(col) + (1 - share) * page
    grDevices::rgb(m[1L, ], m[2L, ], m[3L, ], maxColorValue = 255)
  }
  vapply(.type_colours(), mix, character(1))
}

.type_colour <- function(type) unname(.type_colours()[type])
.type_fill   <- function(type) unname(.type_fills()[type])

# The river itself, and the text.
.colour <- function(which) {
  role <- c(river = "simulated", ink = "ink", soft = "soft", paper = "paper")
  unname(reach.viz::flood_colours()[role[which]])
}

# A map or a diagram has no axes to read.
.map_theme <- function(base_size = 11) {
  none <- ggplot2::element_blank()
  reach.viz::theme_flood(base_size, grid = "none") +
    ggplot2::theme(axis.text = none, axis.title = none, axis.line.x = none,
                   axis.ticks.x = none, panel.grid.major = none)
}

#' Themes
#'
#' Three looks for the app: `"light"` (default), `"dark"`, and
#' `"colorblind"`, a light look whose colours come from the Okabe-Ito
#' palette, which stays distinguishable with the common forms of colour
#' blindness. The theme also sets the default construct colours in path
#' diagrams and the colours of plots (see `pl_set_theme()`).
pl_themes <- function() c(Light = "light", Dark = "dark", `Colour-blind safe` = "colorblind")

app_theme <- function(name = "light") {
  name <- match.arg(name, pl_themes())
  font <- bslib::font_collection("system-ui", "-apple-system", "Segoe UI", "Roboto", "sans-serif")
  switch(name,
    light = bslib::bs_theme(version = 5, primary = "#0f766e", secondary = "#475569", success = "#15803d",
                            base_font = font, "navbar-bg" = "#0f766e"),
    dark = bslib::bs_theme(version = 5, bg = "#0f172a", fg = "#e2e8f0", primary = "#2dd4bf", secondary = "#94a3b8",
                           success = "#4ade80", base_font = font, "navbar-bg" = "#134e4a"),
    colorblind = bslib::bs_theme(version = 5, primary = "#0072B2", secondary = "#555555", success = "#009E73",
                                 warning = "#E69F00", danger = "#D55E00", info = "#56B4E9",
                                 base_font = font, "navbar-bg" = "#0072B2"))
}

# Plot colours for each theme: main series, two accents, neutral, grid
theme_plot_colors <- function(name = "light") {
  switch(name,
    colorblind = list(main = "#0072B2", accent = "#E69F00", accent2 = "#D55E00", neutral = "#555555",
                      grid = "#cccccc", text = "#333333"),
    list(main = "#0f766e", accent = "#b45309", accent2 = "#1d4ed8", neutral = "#475569",
         grid = "#cbd5e1", text = "#334155"))
}

# Default diagram colours (palette names) for each kind of construct
theme_diagram_groups <- function(name = "light") {
  if (identical(name, "colorblind"))
    list(`Mode A` = "oi_blue", `Mode B` = "oi_orange", `Higher-order` = "oi_vermillion", Interaction = "oi_purple")
  else list(`Mode A` = "teal", `Mode B` = "amber", `Higher-order` = "blue", Interaction = "violet")
}

#' Use a theme's colours in diagrams and plots drawn from R
#'
#' Sets the `plsstudio.theme` option; returns the previous value invisibly.
pl_set_theme <- function(name = c("light", "dark", "colorblind")) {
  name <- match.arg(name)
  invisible(options(plsstudio.theme = name)$plsstudio.theme)
}

current_theme <- function() getOption("plsstudio.theme", "light")
plot_colors <- function() theme_plot_colors(current_theme())

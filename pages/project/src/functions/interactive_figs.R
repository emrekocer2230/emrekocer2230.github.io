################################################################################
# Script:  interactive_figs.R
# Author:  Emre Kocer
#
# Purpose: Helpers that turn the figure scripts into the interactive charts on
#          the website (used by the Parks story page and the thesis page).
#            run_figure_scripts()  runs every figure script twice and keeps
#                                  its plot (light, and dark for dark mode)
#            interactive_fig()     builds the light and dark ggiraph widgets
#
# Inputs:  a folder of figure scripts that each build a ggplot called p
# Outputs: the two functions above
################################################################################

library(ggiraph)
source(here::here("pages", "project", "src", "functions", "theme_parks.R"))

# Run each script in `dir` whose name matches `pattern`, twice:
#   light  light palette (this run also saves the png)
#   dark   dark palette for the site's dark mode (options(parks.dark = TRUE);
#          the save_plot_as_png() line is skipped, so the pngs stay light)
# Returns list(light = list(<id> = p, ...), dark = list(...)), where <id> is
# the first five characters of the file name (e.g. "fig01").
run_figure_scripts <- function(dir, pattern = "^fig[0-9]{2}_.*\\.R$") {
  out <- list(light = list(), dark = list())
  for (f in list.files(dir, pattern = pattern, full.names = TRUE)) {
    id <- substr(basename(f), 1, 5)

    env <- new.env()
    source(f, local = env)
    out$light[[id]] <- env$p

    code <- readLines(f)
    code <- code[!grepl("^\\s*save_plot_as_png\\(", code)]
    env_dark <- new.env()
    options(parks.dark = TRUE)
    eval(parse(text = code), envir = env_dark)
    options(parks.dark = FALSE)
    out$dark[[id]] <- env_dark$p
  }
  out
}

# Interactive version of a figure, in a light and a dark copy; the site's CSS
# shows the copy that matches the color mode. The same hover style is used on
# every chart: the hovered item stays solid and everything else fades.
# `number` is the figure number used in the screen-reader label.
interactive_fig <- function(light, dark, w, h, number) {
  clear <- theme(plot.background   = element_rect(fill = "transparent", color = NA),
                 panel.background  = element_rect(fill = "transparent", color = NA),
                 legend.background = element_rect(fill = "transparent", color = NA),
                 legend.key        = element_rect(fill = "transparent", color = NA))
  tip_colors <- c(light = "background:#fff;color:#22201c;border:1px solid #ddd;",
                  dark  = "background:#16291f;color:#ece6d8;border:1px solid rgba(255,255,255,.15);")
  label <- sprintf("Interactive version of Figure %d. The Static tab has the image with a full text description.",
                   number)
  aria  <- sprintf("function(el){el.setAttribute('role','img');el.setAttribute('aria-label',%s);}",
                   jsonlite::toJSON(label, auto_unbox = TRUE))

  widget <- function(plot, mode) {
    old <- theme_set(theme_parks(dark = mode == "dark"))
    on.exit(theme_set(old))
    girafe(
      ggobj = plot + clear,
      width_svg = w, height_svg = h, bg = "transparent",
      options = list(
        opts_hover(css = "opacity:1;"),
        opts_hover_inv(css = "opacity:0.3;"),
        opts_hover_key(css = "opacity:1;stroke-width:2px;"),
        opts_tooltip(css = paste0(tip_colors[[mode]], "padding:6px 9px;border-radius:6px;",
                                  "font-family:Inter,sans-serif;font-size:13px;"),
                     use_fill = FALSE),
        opts_selection(type = "none"),
        opts_toolbar(saveaspng = FALSE)
      )
    ) |>
      htmlwidgets::onRender(aria)
  }

  htmltools::tagList(
    htmltools::div(class = "chart-light", widget(light, "light")),
    htmltools::div(class = "chart-dark",  widget(dark, "dark"))
  )
}

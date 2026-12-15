## functions and settings for highcharter plots

# set options to use comma separator for 1000s
hcoptslang <- getOption("highcharter.lang")
hcoptslang$thousandsSep <- ","
options(highcharter.lang = hcoptslang)

# set fonts to use as defaults
default_fonts <- c("GT-America", "sans-serif")
header_font <- c("GT-America", "sans-serif")
header_weight <- 700

### display formatters with the arguments of scales' comma(), percent() and
### dollar(), but halves round up (2.5 is 3, 0.625 is 63%) instead of to the
### even digit. They mask the scales versions once this file is sourced.
half_up <- function(x, accuracy) janitor::round_half_up(x / accuracy) * accuracy

comma <- function(x, accuracy = 1, scale = 1, ...) {
  scales::comma(half_up(x * scale, accuracy) / scale, accuracy = accuracy, scale = scale, ...)
}

percent <- function(x, accuracy = 1, scale = 100, ...) {
  scales::percent(half_up(x * scale, accuracy) / scale, accuracy = accuracy, scale = scale, ...)
}

dollar <- function(x, accuracy = 1, scale = 1, ...) {
  scales::dollar(half_up(x * scale, accuracy) / scale, accuracy = accuracy, scale = scale, ...)
}

### crime rates per 100,000 residents show whole numbers, except homicide
### rates, which are small and show one decimal; zero is "0" and missing is ""
format_rate_100k <- function(x, homicide = FALSE) {
  homicide <- rep_len(homicide, length(x))
  out <- ifelse(homicide, comma(x, 0.1), comma(x, 1))
  out[out == "0.0"] <- "0"
  ifelse(is.na(x), "", out)
}

### table cells show missing values as a dash, explained in a note under each table
### screen readers skip the dash, so they read "not available" in its place
na_text <- paste0(
  '<span aria-hidden="true">—</span>',
  '<span class="visually-hidden">not available</span>'
)

### reactable cell functions for rate columns, so tables match tooltips
### reactable also passes the row index, which these ignore
rate_100k_cell <- function(value, ...) {
  if (is.na(value)) na_text else format_rate_100k(value)
}
homicide_rate_100k_cell <- function(value, ...) {
  if (is.na(value)) na_text else format_rate_100k(value, homicide = TRUE)
}

### default series colors, in order, from site_colors in R/page-data.R
chart_pal <- unname(site_colors[c("blue", "navy", "slate", "teal", "dark_blue", "muted")])

# define theme for highcharter
hc_theme_jc <- hc_theme_merge(
  hc_theme_smpl(),
  hc_theme(
    colors = chart_pal,
    chart = list(
      style = list(fontFamily = default_fonts, color = site_colors[["muted"]])
    ),
    title = list(style = list(fontFamily = header_font, color = site_colors[["text"]],
                              fontSize = "24px")),
    subtitle = list(style = list(fontFamily = default_fonts, fontSize = "16px",
                                 color = site_colors[["muted"]])),
    ### hc_theme_smpl() sets light gray axis lines and a vertical grid line at
    ### every x value; these replace them, leaving only the y-axis grid lines
    xAxis = list(lineColor = site_colors[["baseline"]], tickColor = site_colors[["baseline"]],
                 gridLineWidth = 0, gridLineColor = site_colors[["grid"]], minorGridLineColor = site_colors[["grid"]],
                 labels = list(style = list(color = site_colors[["muted"]]))),
    yAxis = list(gridLineColor = site_colors[["grid"]], lineColor = site_colors[["grid"]],
                 minorGridLineColor = site_colors[["grid"]], tickColor = site_colors[["grid"]],
                 labels = list(style = list(color = site_colors[["muted"]]))),
    ### legend items only label the chart, so they don't look or act like buttons
    legend = list(
      align = "center", verticalAlign = "bottom",
      itemStyle = list(cursor = "default"),
      itemHoverStyle = list(color = site_colors[["dark_gray"]], cursor = "default"),
      accessibility = list(enabled = FALSE)
    ),
    ### HTML captions wrap in the browser; long right-aligned SVG captions clip at the left
    caption = list(align = "right", useHTML = TRUE, style = list(textAlign = "right", whiteSpace = "normal")),
    plotOptions = list(
      series = list(states = list(inactive = list(opacity = 1))),
      line = list(marker = list(enabled = TRUE)),
      spline = list(marker = list(enabled = TRUE)),
      area = list(marker = list(enabled = TRUE)),
      areaspline = list(marker = list(enabled = TRUE))
    )
  )
)

render_image <- JS("
  function(){
    this.renderer.image('https://csg-state-violent-crime.netlify.app/img/csgjc-logo.png', 30, this.chartHeight - 37, 140.1, 30)
    .add();
  }")

render_image_print <- JS("
  function(){
    logo=this.renderer.image('https://csg-state-violent-crime.netlify.app/img/csgjc-logo.png', 30, this.chartHeight - 37, 140.1, 30)
    .add(); this.print();
  }")

render_image_remove <- JS("function(){logo.element.remove();}")

### cancel legend clicks, which would hide series or map color classes
lock_legend <- JS("
  function() {
    this.legend.allItems.forEach(function(item) {
      Highcharts.addEvent(item, 'legendItemClick', function(e) { e.preventDefault(); });
    });
  }")

### title case for chart titles and subtitles: capitalizes the first letter of
### each word and each hyphenated part, keeps small words lowercase unless they
### start the text or a sentence, and never lowercases a letter, so "U.S." and
### names keep their capitals
title_small_words <- c("a", "an", "and", "as", "at", "but", "by", "for", "from", "in",
                       "nor", "of", "on", "or", "per", "the", "to", "vs.", "with")

title_case <- function(x) {
  vapply(x, function(text) {
    if (is.na(text) || !nzchar(text)) return(text)
    words <- strsplit(text, " ", fixed = TRUE)[[1]]
    ### a word ending in . : ? or ! ends a sentence, except abbreviations like "U.S." and "vs."
    ends_sentence <- grepl("[.:?!]$", words) & !grepl("^([A-Za-z]\\.)+$", words) & words != "vs."
    capped <- vapply(seq_along(words), function(i) {
      word <- words[i]
      bare <- tolower(gsub("^[(\"'“‘]+|[,;)\"'”’]+$", "", word))
      if (i > 1 && !ends_sentence[i - 1] && bare %in% title_small_words) return(word)
      parts <- strsplit(word, "-", fixed = TRUE)[[1]]
      ### capitalize the first letter after any opening parenthesis or quote
      paste(sub("^([(\"'“‘]*)([a-z])", "\\1\\U\\2", parts, perl = TRUE), collapse = "-")
    }, character(1))
    paste(capped, collapse = " ")
  }, character(1), USE.NAMES = FALSE)
}

### every chart title and subtitle goes through these; titles are in title case,
### and so is a subtitle on a chart with an empty title, which stands in for it.
### Either can be set first: an empty title also recases a subtitle already set.
has_empty_title <- function(hc) identical(hc$x$hc_opts$title$text, "")

hc_chart_title <- function(hc, text, ...) {
  hc <- hc_title(hc, text = if (is.null(text)) text else title_case(text), ...)
  subtitle <- hc$x$hc_opts$subtitle$text
  if (has_empty_title(hc) && !is.null(subtitle)) hc$x$hc_opts$subtitle$text <- title_case(subtitle)
  hc
}

hc_chart_subtitle <- function(hc, text, ...) {
  if (!is.null(text) && has_empty_title(hc)) text <- title_case(text)
  hc_subtitle(hc, text = text, ...)
}

# define default setup for highcharter plots
# add and configure exporting and accessibility modules
# set justice center theme
# set default tooltip text to be in input data column `tooltip`
hc_setup <- function(x) {
  ### describe every point to screen readers, even on maps with over 200 counties
  x$x$hc_opts$accessibility$series$pointDescriptionEnabledThreshold <- FALSE

  hc_add_dependency(x, name = "modules/exporting.js") |>
    hc_add_dependency(name = "modules/offline-exporting.js") |>
    hc_add_dependency(name = "modules/accessibility.js") |>
    hc_exporting(
      enabled = TRUE,
      buttons = list(contextButton = list(menuItems = list("downloadPNG", "printChart"))),
      accessibility = list(enabled = TRUE)
    ) |>
    hc_add_theme(hc_theme_jc) |>
    hc_tooltip(formatter = JS("function(){return(this.point.tooltip)}")) |>
    hc_plotOptions(
      series = list(animation = FALSE),
      accessibility = list(
        enabled = TRUE,
        keyboardNavigation = list(enabled = TRUE)
      )
    ) |>
    hc_xAxis(
      title = "",
      labels = list(y = 25)
    ) |>
    hc_yAxis(
      title = "",
      labels = list(format = "{value:,.0f}")
    ) |>
  hc_exporting(
    chartOptions = list(
      chart = list(
        events = list(
          load = render_image
        )
      )
    )
  ) |>
  hc_chart(
    events = list(
      load = lock_legend,
      beforePrint = render_image_print,
      afterPrint = render_image_remove
    )
  )
}

# Keep chart-specific axis limits in one place. Values are in plotted units.
chart_bounds <- function(values, expansion = 0.5, floor = NULL, ceiling = NULL) {
  rng <- range(values, na.rm = TRUE)
  padding <- diff(rng) * expansion
  bounds <- c(rng[1] - padding, rng[2] + padding)
  if (!is.null(floor)) bounds[1] <- max(bounds[1], floor)
  if (!is.null(ceiling)) bounds[2] <- min(bounds[2], ceiling)
  bounds
}

### changes as the whole numbers map tooltips show, so a state's class matches its
### tooltip; a change that rounds to 0 stays as is, so it keeps its direction
round_change <- function(x) dplyr::if_else(round(x) == 0, x, round(x))

### colorAxis dataClasses from the breaks between classes, one color per class
### breaks sit at the low end of each class, so 45 falls in "45–55%"; Highcharts
### does that only with the classes in ascending order
### labels default to the class ranges
map_data_classes <- function(breaks, colors, suffix = "", labels = NULL) {
  n <- length(breaks)
  labels <- labels %||% c(
    paste0("Under ", breaks[1], suffix),
    paste0(breaks[-n], "–", breaks[-1], suffix),
    paste0(breaks[n], suffix, " or more")
  )
  stopifnot(length(colors) == n + 1, length(labels) == n + 1)
  from <- c(NA, breaks)
  to <- c(breaks, NA)
  lapply(seq_along(colors), \(i) {
    Filter(Negate(is.na), list(from = from[i], to = to[i], color = colors[i], name = labels[i]))
  })
}

### dark border on every map legend square, so white and pale classes show on the white page
outline_legend_symbols <- JS(paste0("
  function() {
    this.legend.allItems.forEach(function(item) {
      if (item.legendSymbol) item.legendSymbol.attr({ stroke: '", site_colors[["dark_gray"]], "', 'stroke-width': 1 });
    });
  }"))

### stripes for places without data, in the second-lightest map shade
### each map's own fill needs an id no other map on the page has, since a pattern
### inside a hidden tab doesn't draw; a legend entry needs none
map_stripes <- function(id = NULL) {
  pattern <- list(
    path = list(d = "M 0 6 L 6 0 M -1 1 L 1 -1 M 5 7 L 7 5", stroke = site_colors[["map_gray_light"]], strokeWidth = 1.8),
    width = 6, height = 6, backgroundColor = site_colors[["white"]]
  )
  if (!is.null(id)) pattern$id <- paste0("map-stripes-", id)
  list(pattern = pattern)
}

### a striped map fill shrinks and flips with the map's own scaling, so this draws
### it as the legend does
scale_map_stripes <- JS("
  function() {
    var pattern = this.container.querySelector('pattern[id^=\"map-stripes\"]');
    var shape = this.container.querySelector('path[fill*=\"map-stripes\"]');
    if (!pattern || !shape) return;
    var drawn = shape.getCTM(), page = this.container.querySelector('svg').getCTM();
    if (!drawn || !drawn.a || !drawn.d) return;
    pattern.setAttribute('patternTransform', 'scale(' + page.a / drawn.a + ',' + page.d / drawn.d + ')');
  }")

### an empty series that gives places without data a striped legend entry
add_no_data_legend <- function(chart, label, ...) {
  hc_add_series(
    chart, type = "map", name = label, data = list(), color = map_stripes(),
    borderColor = map_border$color, borderWidth = map_border$width,
    colorAxis = FALSE, accessibility = list(enabled = FALSE), ...
  )
}

### legend squares for a map with classes
hc_class_legend <- function(chart) {
  hc_legend(chart, align = "center", verticalAlign = "bottom", layout = "horizontal",
            symbolRadius = 0, symbolHeight = 14, symbolWidth = 14)
}

### outline the legend and size the stripes on each render; hc_setup() sets the
### load event, so this leaves it alone
hc_map_finish <- function(chart) {
  chart |>
    hc_add_dependency("modules/pattern-fill.js") |>
    hc_chart(events = list(render = JS(paste0(
      "function() { (", outline_legend_symbols, ").call(this); (", scale_map_stripes, ").call(this); }"
    ))))
}

### spec$tooltip names the tooltip_* column this map shows
### spec$colors run from the lowest value to the highest. spec$breaks and
### spec$class_labels make them classes of rounded changes; without breaks they
### blend into a gradient from zero
### spec$class_suffix ends the default class labels, and spec$high_first lists the
### highest class first in the legend
### spec$no_data labels the striped states in the legend of a map with classes
state_map_chart <- function(data, map, spec) {
  if (!is.null(spec$tooltip)) {
    data$tooltip <- data[[spec$tooltip]]
    data <- dplyr::select(data, -dplyr::starts_with("tooltip_"))
  }
  classed <- !is.null(spec$breaks)
  if (classed) data[[spec$value]] <- round_change(data[[spec$value]])

  chart <- highchart() |>
    hc_add_series_map(
      map = map, df = data, joinBy = c("state_abb", "state_abbr"),
      value = spec$value, nullColor = map_stripes(gsub("_", "-", spec$value)),
      borderColor = map_border$color, borderWidth = map_border$width,
      nullInteraction = isTRUE(spec$null_interaction),
      dataLabels = list(
        enabled = TRUE, format = "{point.state_abb}",
        style = list(fontSize = "13px", fontFamily = default_fonts,
                     fontWeight = 700, textOutline = 0)
      ),
      accessibility = list(point = list(valueDescriptionFormat = spec$accessibility))
    ) |>
    hc_chart_title(spec$title) |>
    hc_chart_subtitle(spec$subtitle) |>
    hc_caption(text = spec$caption, align = "right",
               style = list(fontFamily = default_fonts)) |>
    hc_setup() |>
    hc_tooltip(style = list(fontFamily = default_fonts)) |>
    hc_plotOptions(series = list(
      states = list(inactive = list(opacity = 1)), cursor = "pointer",
      accessibility = list(enabled = TRUE,
                           keyboardNavigation = list(enabled = TRUE)),
      point = list(events = list(click = JS(
        "function(){window.top.location.href = this.options.url}"
      )))
    ))

  chart <- if (classed) {
    chart |>
      hc_colorAxis(dataClasses = map_data_classes(spec$breaks, spec$colors, spec$class_suffix %||% "", spec$class_labels)) |>
      hc_class_legend() |>
      hc_legend(reversed = isTRUE(spec$high_first))
  } else {
    chart |>
      hc_colorAxis(
        min = 0, endOnTick = TRUE, startOnTick = TRUE,
        stops = color_stops(length(spec$colors), spec$colors),
        labels = list(format = spec$label_format,
                      ### keeps the last label, such as "1,000", from being cut short
                      style = list(fontSize = "12px", fontFamily = default_fonts,
                                   textOverflow = "none", whiteSpace = "nowrap"))
      ) |>
      hc_legend(align = "center", verticalAlign = "bottom", layout = "horizontal",
                symbolHeight = 25, symbolWidth = spec$legend_width, x = 0, y = 0)
  }
  if (!is.null(spec$no_data)) {
    ### a reversed legend lists the lowest index last
    chart <- add_no_data_legend(chart, spec$no_data, legendIndex = if (isTRUE(spec$high_first)) -1 else 1)
  }
  hc_map_finish(chart)
}

### spline trend by year, padded with chart_bounds()
### compare = TRUE draws one line per state_name, with the US dashed in black,
### and labels each line's end with its name and label_format value in place
### of a legend
### value_label and value_format describe each point to screen readers
trend_chart <- function(data, value, title, subtitle = NULL, caption, value_label,
                        value_format = "{point.y:.1f}", label_format = value_format,
                        color = site_colors[["blue"]], compare = FALSE, expansion = 0.5,
                        floor = 0, ceiling = NULL, y_format = NULL, y_formatter = NULL) {
  bounds <- chart_bounds(data[[value]], expansion = expansion, floor = floor, ceiling = ceiling)
  accessibility <- list(point = list(valueDescriptionFormat = paste0(
    if (compare) "{point.series.name}, ", "year: {point.x:.0f}, ", value_label, ": ", value_format
  )))

  chart <- if (compare) {
    data$state_name <- forcats::fct_relevel(data$state_name, "United States", after = Inf)
    hchart(data, "spline", hcaes(year, !!rlang::sym(value), group = state_name),
           color = c(color, site_colors[["text"]]), dashStyle = c("solid", "dash"),
           accessibility = accessibility)
  } else {
    hchart(data, "spline", hcaes(year, !!rlang::sym(value)),
           color = color, accessibility = accessibility)
  }

  chart <- chart |>
    hc_chart_title(title) |>
    hc_caption(text = caption) |>
    hc_yAxis(min = bounds[1], max = bounds[2], endOnTick = FALSE) |>
    hc_legend(enabled = FALSE)
  if (!is.null(subtitle)) chart <- hc_chart_subtitle(chart, subtitle)

  ### label options merge into hc_setup()'s labels, so they go after it
  ### y_format replaces its format; y_formatter works alongside it because
  ### Highcharts uses formatter over format
  chart <- hc_setup(chart)
  if (compare) {
    chart <- compare_end_labels(chart, label_format) |>
      hc_chart(marginRight = end_label_margin, events = list(render = end_labels))
  }
  if (!is.null(y_format)) chart <- hc_yAxis(chart, labels = list(format = y_format))
  if (!is.null(y_formatter)) chart <- hc_yAxis(chart, labels = list(formatter = JS(y_formatter)))
  chart
}

### hollow markers on every point in year, outlined in the series color
### series without their own color take it from the chart's hc_colors() palette
hc_hollow_year <- function(chart, year) {
  series_list <- chart$x$hc_opts$series
  palette <- chart$x$hc_opts$colors
  chart$x$hc_opts$series <- lapply(seq_along(series_list), function(i) {
    series <- series_list[[i]]
    color <- series$color %||% palette[(i - 1) %% length(palette) + 1]
    if (length(color) != 1) stop("hc_hollow_year() needs a color for every series")
    series$data <- lapply(series$data, function(point) {
      if (isTRUE(point$x == year)) {
        point$marker <- list(fillColor = "#FFFFFF", lineColor = color, lineWidth = 2)
      }
      point
    })
    series
  })
  chart
}

### labels at the right end of each series in place of a legend
### a series' custom options can set label (default its name), short (used on
### charts narrower than 500px), value (a format string for a second line) and
### color (default the series color, darkened only as far as needed for 4.5:1
### contrast on white)
### labels start at each line's latest point with a value; a value from before
### the chart's last year names its year
### close labels push apart, and the right margin widens to fit them
### the accessibility module already names each series, so labels are hidden
### from screen readers
end_labels <- JS("
  function() {
    var chart = this, lineHeight = 14, pad = 3;
    var narrow = chart.chartWidth < 500;
    var lastX = chart.xAxis[0].dataMax;
    var luminance = function(rgba) {
      var c = rgba.slice(0, 3).map(function(v) {
        v /= 255;
        return v <= 0.03928 ? v / 12.92 : Math.pow((v + 0.055) / 1.055, 2.4);
      });
      return 0.2126 * c[0] + 0.7152 * c[1] + 0.0722 * c[2];
    };
    var readable = function(color) {
      for (var i = 0; i <= 10; i++) {
        var c = Highcharts.color(color).brighten(-i / 10);
        if (1.05 / (luminance(c.rgba) + 0.05) >= 4.5) return c.get('rgb');
      }
      return '#000000';
    };
    (chart.endLabels || []).forEach(function(label) { label.destroy(); });
    var items = chart.series.map(function(s) {
      var points = s.visible ? s.points.filter(function(p) { return !p.isNull; }) : [];
      if (!points.length) return null;
      var p = points.reduce(function(a, b) { return b.x > a.x ? b : a; });
      var custom = s.options.custom || {};
      var lines = [(narrow && custom.short) || custom.label || s.name];
      if (custom.value) {
        var value = Highcharts.format(custom.value, { point: p, series: s });
        lines.push(p.x < lastX ? value + ' (' + p.x + ')' : value);
      }
      var height = lines.length * lineHeight;
      var color = custom.color || readable(s.color);
      return { lines: lines, color: color, height: height, top: p.plotY - height / 2 };
    }).filter(Boolean).sort(function(a, b) { return a.top - b.top; });
    items.forEach(function(item, i) {
      if (i > 0) item.top = Math.max(item.top, items[i - 1].top + items[i - 1].height + pad);
    });
    var last = items[items.length - 1];
    var overflow = last ? last.top + last.height - chart.plotHeight : 0;
    if (overflow > 0) items.forEach(function(item) { item.top -= overflow; });
    chart.endLabels = items.map(function(item) {
      return chart.renderer
        .text(item.lines.join('<br>'), chart.plotLeft + chart.plotWidth + 8, chart.plotTop + item.top + 11)
        .css({ color: item.color, fontSize: '12px', fontWeight: 600, lineHeight: lineHeight + 'px' })
        .attr({ 'aria-hidden': true })
        .add();
    });
    var width = Math.max.apply(null, chart.endLabels.map(function(label) { return label.getBBox().width; }).concat(0));
    var margin = Math.ceil(width) + 16;
    if (Math.abs(margin - (chart.options.chart.marginRight || 0)) > 1) {
      chart.update({ chart: { marginRight: margin } });
    }
  }")

### starting right margin for end labels, before end_labels measures them
end_label_margin <- 110

### short end labels for state comparison charts on narrow screens
state_short_names <- c(rlang::set_names(state.abb, state.name), "District of Columbia" = "DC")

### custom options end_labels reads for a state and U.S. comparison; value is
### the format string for each label's second line
### the U.S. reads "U.S." at every width
compare_end_labels <- function(chart, value) {
  chart$x$hc_opts$series <- lapply(chart$x$hc_opts$series, function(series) {
    series$custom <- if (series$name == "United States") {
      list(label = "U.S.", value = value)
    } else {
      list(short = unname(state_short_names[series$name]), value = value)
    }
    series
  })
  chart
}

### end labels for one line per offense, with a short name for aggravated
### assault on narrow charts; value is the format string for the second line
offense_end_labels <- function(chart, value) {
  chart$x$hc_opts$series <- lapply(chart$x$hc_opts$series, function(series) {
    series$custom <- list(value = value)
    if (series$name == "Aggravated assault") series$custom$short <- "Agg. assault"
    series
  })
  chart |>
    hc_legend(enabled = FALSE) |>
    hc_chart(marginRight = end_label_margin, events = list(render = end_labels))
}

### stacked columns of offense rates per 100k, one column per year
### data needs rate_label, the rate as tooltips show it, for screen readers
### colors follow the order of the group levels
offense_column_chart <- function(data, title, colors,
                                 caption = "FBI UCR Program, state crime estimates") {
  hchart(data, "column", hcaes(year, incidents_reported_rate_total, group = group),
         stacking = "normal", groupPadding = 0.05,
         accessibility = list(point = list(
           valueDescriptionFormat = "{point.series.name}, year: {point.x:.0f}, incidents per 100,000 residents: {point.rate_label}"
         ))) |>
    hc_colors(colors) |>
    hc_chart_title(title) |>
    hc_chart_subtitle("Crime reported to police per 100,000 residents") |>
    hc_caption(text = caption) |>
    hc_legend(reversed = TRUE) |>
    hc_setup()
}

### reported rate trend for one offense in place, e.g., "Robbery in New York",
### subtitled "Robbery incidents reported to police per 100,000 residents" and
### drawn in the offense's color
### data needs rate_label, the rate as tooltips show it, for screen readers
offense_trend_chart <- function(data, offense, place,
                                caption = "FBI UCR Program, state crime estimates",
                                compare = FALSE) {
  trend_chart(
    dplyr::filter(data, group == offense), "incidents_reported_rate_total",
    paste(offense, "in", place),
    paste(offense, "incidents reported to police per 100,000 residents"), caption,
    value_label = paste(tolower(offense), "incidents per 100,000 residents"),
    value_format = "{point.rate_label}",
    color = offense_color(offense), compare = compare
  )
}

### backlog charts styled like the Crime Without Consequence microsite: larger
### type and bordered cards, in the site colors and GT America
### hc_add_theme() replaces the theme hc_setup() adds, so this builds on hc_theme_jc
hc_theme_microsite <- hc_theme_merge(
  hc_theme_jc,
  hc_theme(
    chart = list(borderColor = site_colors[["frame"]], borderWidth = 1, borderRadius = 0),
    title = list(style = list(fontSize = "22px", fontWeight = "700")),
    subtitle = list(style = list(fontSize = "15px")),
    caption = list(style = list(color = site_colors[["muted"]], fontSize = "13px")),
    xAxis = list(labels = list(style = list(fontSize = "13px"))),
    yAxis = list(labels = list(style = list(fontSize = "13px"))),
    legend = list(itemStyle = list(color = site_colors[["text"]], fontSize = "14px", fontWeight = "600")),
    tooltip = list(backgroundColor = "#FFFFFF", borderColor = site_colors[["border"]],
                   borderRadius = 8, style = list(color = site_colors[["text"]], fontSize = "14px"))
  )
)

### sets the chart's long description for screen readers and keeps the other
### accessibility options hc_setup() set
hc_describe <- function(chart, text) {
  chart$x$hc_opts$accessibility$description <- text
  chart
}

### compact JS number format, e.g., 1.31M, 563K, 25.3K or 840
### trim drops trailing zeros and dm sets the decimals for millions
compact_number_js <- "var fmt = function(v, trim, dm) {
    var a = Math.abs(v), out;
    dm = (dm === undefined) ? 2 : dm;
    if (a >= 1e6) { out = (v / 1e6).toFixed(dm); return (trim ? String(+out) : out) + 'M'; }
    if (a >= 1e3) { out = (v / 1e3).toFixed(a >= 1e5 ? 0 : 1); return (trim ? String(+out) : out) + 'K'; }
    return String(Math.round(v));
  };"

### y-axis labels in compact numbers; plus labels read +1M, +2M, with a black
### "?" at the baseline because the backlog from earlier years is unknown
compact_axis_labels <- function(plus = FALSE) {
  zero <- if (plus) paste0("'<span style=\"color:", site_colors[["text"]], ";font-weight:900\">?</span>'") else "'0'"
  value <- if (plus) "'+' + fmt(v, true)" else "fmt(v, true)"
  JS(paste0("function() { ", compact_number_js, "
    var v = this.value;
    if (v === 0) return ", zero, ";
    return ", value, ";
  }"))
}

compact_point_label <- JS(paste0("function() { ", compact_number_js, " return fmt(this.y, false); }"))

### the series name at its last point with a value
last_point_name_label <- JS("function() {
  var points = this.series.points.filter(function(p) { return p.y !== null; });
  return this.point === points[points.length - 1] ? this.series.name : null;
}")

### the last point's value with a plus sign, e.g., +4.3M
backlog_end_label <- JS(paste0("function() { ", compact_number_js, "
  return this.point.index === this.series.data.length - 1 ? '+' + fmt(this.y, true, 1) : null;
}"))

### render event that draws a note and a dotted line down to the baseline,
### saying the backlog adds to unsolved crime from before first_year
### note_frac places the note's center as a share of the y-axis range, and
### end_frac ends the line that share of the plot height above the baseline
### the note's box is saved so backlog_tooltip_position() can steer around it
backlog_note <- function(first_year, note_frac = 0.45, max_width = 170, end_frac = 0.09) {
  JS(paste0("function() {
  var chart = this, accent = '", site_colors[["text"]], "', axis = chart.yAxis[0];
  if (chart.noteGroup) chart.noteGroup.destroy();
  var g = chart.renderer.g('not-starting-at-zero-note').attr({ zIndex: 7 }).add();
  chart.noteGroup = g;
  var xEnd = chart.plotLeft + 2;
  var yEnd = chart.plotTop + chart.plotHeight * (1 - ", end_frac, ");
  var yCenter = axis.toPixels(axis.min + ", note_frac, " * (axis.max - axis.min));
  var html = '<span style=\"color:' + accent + ';font-weight:700\">Not starting at zero:</span> ' +
             'added on top of unsolved crimes from before ", first_year, "';
  var note = chart.renderer.label(html, xEnd + 6, 0, 'rect')
    .css({ width: Math.min(", max_width, ", chart.plotWidth * 0.3) + 'px', color: '#000000', fontSize: '13px' })
    .attr({ fill: 'none', padding: 8, zIndex: 8 })
    .add(g);
  var box = note.getBBox();
  note.attr({ y: yCenter - box.height / 2 });
  chart.renderer.path(['M', xEnd + 22, yCenter + box.height / 2, 'L', xEnd, yEnd])
    .attr({ stroke: accent, 'stroke-width': 1.5, 'stroke-dasharray': '3,3', fill: 'none', zIndex: 7 })
    .add(g);
  chart.noteBox = { left: xEnd + 6, right: xEnd + 6 + box.width,
                    top: yCenter - box.height / 2, bottom: yCenter + box.height / 2 };
}"))
}

### tooltips sit beside the point inside the plot, and drop below the note
### when they would cover it
backlog_tooltip_position <- JS("function(labelWidth, labelHeight, point) {
  var chart = this.chart, gap = 12;
  var plotBottom = chart.plotTop + chart.plotHeight;
  var px = chart.plotLeft + point.plotX, py = chart.plotTop + point.plotY;
  var x = px + gap;
  if (x + labelWidth > chart.plotLeft + chart.plotWidth) x = px - labelWidth - gap;
  var y = Math.min(Math.max(py - labelHeight / 2, chart.plotTop), plotBottom - labelHeight);
  var nb = chart.noteBox;
  if (nb && x < nb.right && x + labelWidth > nb.left && y < nb.bottom && y + labelHeight > nb.top) {
    y = Math.min(nb.bottom + 6, plotBottom - labelHeight);
  }
  return { x: x, y: y };
}")

### each offense's share of the latest year's backlog, largest first
### offenses is add_backlog() output by offense
backlog_shares <- function(offenses) {
  offenses |>
    dplyr::filter(year == max(year)) |>
    dplyr::mutate(group = as.character(group), share = backlog / sum(backlog)) |>
    dplyr::arrange(dplyr::desc(share)) |>
    dplyr::select(group, share)
}

### tooltip counts, with "not available" for years without a solve rate
backlog_count <- function(x) dplyr::if_else(is.na(x), "not available", comma(x))

### caption note naming the solve rates the backlog leaves out, e.g., "Solve
### rates are not shown for all offenses in 2021 or for homicide and rape in
### 2022, so ...", and the years an unsplit slice holds offenses together, or ""
### offenses and totals are add_backlog() output
backlog_missing_note <- function(offenses, totals) {
  unsplit <- if ("unsplit" %in% names(offenses)) offenses$unsplit %in% TRUE else rep(FALSE, nrow(offenses))
  unsplit_years <- offenses$year[unsplit & !is.na(offenses$incidents_unsolved)]
  offenses <- offenses[!unsplit, ]
  n_offenses <- dplyr::n_distinct(offenses$group)
  hidden <- offenses |>
    dplyr::filter(is.na(incidents_unsolved)) |>
    dplyr::summarize(groups = list(sort(tolower(as.character(group)))), .by = year)
  ### a missing total with every offense shown hides the whole year
  whole_years <- sort(union(hidden$year[lengths(hidden$groups) == n_offenses],
                            setdiff(totals$year[is.na(totals$incidents_unsolved)], hidden$year)))
  partial <- dplyr::filter(hidden, lengths(groups) < n_offenses, !year %in% whole_years)
  combined <- dplyr::filter(partial, year %in% unsplit_years)
  partial <- dplyr::filter(partial, !year %in% unsplit_years)

  pieces <- c(
    if (length(whole_years) > 0) paste("all offenses in", knitr::combine_words(whole_years)),
    vapply(seq_len(nrow(partial)), \(i) {
      paste(knitr::combine_words(partial$groups[[i]]), "in", partial$year[i])
    }, character(1))
  )
  missing <- if (length(pieces) > 0) {
    paste0("Solve rates are not shown for ",
           knitr::combine_words(pieces, sep = ", for ", and = " or for ", oxford_comma = FALSE),
           ", so the backlog leaves out those crimes and is a minimum.")
  }
  together <- vapply(seq_len(nrow(combined)), \(i) {
    groups <- combined$groups[[i]]
    paste0("In ", combined$year[i], ", ", knitr::combine_words(groups),
           if (length(groups) > 1) " are" else " is", " counted together, not broken out, because ",
           if (length(groups) > 1) "their separate solve rates are" else "its own solve rate is", " not shown.")
  }, character(1))
  paste(c(missing, together), collapse = " ")
}

### a reported, solved and unsolved trend and a backlog stacked by offense
### totals and offenses are add_backlog() output; place reads in titles, e.g.,
### "Ohio"; y_expansion is headroom above the largest value and x_pad the space
### in years beside the first and last year
backlog_charts <- function(totals, offenses, place,
                           caption = "FBI UCR Program, state crime estimates and clearances",
                           y_expansion = 0.2, x_pad = 0.4) {
  years <- totals$year
  first_year <- min(years)
  last_year <- max(years)
  ### unsplit slices (see add_backlog()) stack on top of the offenses
  unsplit_groups <- unique(as.character(offenses$group[offenses$unsplit %in% TRUE]))
  slice_colors <- c(offense_colors, setNames(rep(backlog_colors[["unsplit"]], length(unsplit_groups)), unsplit_groups))
  offense_order <- names(slice_colors)
  offenses <- offenses |>
    dplyr::filter(group %in% offense_order) |>
    dplyr::mutate(group = factor(group, levels = offense_order))
  if (nrow(offenses) != length(offense_order) * length(years)) {
    stop("Backlog charts need every offense in every year for ", place, call. = FALSE)
  }

  ### the slices must add up to the total line, or the chart contradicts itself;
  ### state totals are sums of their offenses, and pooled US offense rates differ
  ### from the pooled total by well under the tolerance
  slice_check <- offenses |>
    dplyr::summarize(slices = sum(backlog), .by = year) |>
    dplyr::inner_join(dplyr::select(totals, year, backlog), by = "year")
  if (any(abs(slice_check$slices - slice_check$backlog) / pmax(slice_check$backlog, 1) > 0.005)) {
    stop("Offense slices do not add up to the total backlog for ", place,
         ". Build state totals with backlog_totals().", call. = FALSE)
  }

  missing_note <- backlog_missing_note(offenses, totals)
  caption <- paste(c(if (missing_note != "") missing_note, caption), collapse = "<br>")

  trend_data <- totals |>
    dplyr::mutate(tooltip = paste0(
      "<b>", year, "</b><br>",
      "Violent crimes reported: ", backlog_count(incidents_reported), "<br>",
      "Violent crimes solved: ", backlog_count(incidents_solved), "<br>",
      "Violent crimes unsolved: ", backlog_count(incidents_unsolved), "<br>",
      "<b>Total unsolved since ", first_year, ": ", comma(backlog), "</b>"
    ))

  ### each offense's unsolved count that year, top to bottom like the slices,
  ### with a matching swatch; in a year with an unsplit count, its offenses
  ### show only in that line
  offense_tooltip <- offenses |>
    dplyr::mutate(unsplit_year = any(group %in% unsplit_groups & !is.na(incidents_unsolved)), .by = year) |>
    dplyr::filter(!is.na(incidents_unsolved) | !(unsplit_year | group %in% unsplit_groups)) |>
    dplyr::arrange(year, dplyr::desc(group)) |>
    dplyr::summarize(
      offense_text = paste0(
        "<span style='color:", slice_colors[as.character(group)], "'>●</span> ",
        group, ": ", backlog_count(incidents_unsolved), collapse = "<br>"
      ),
      .by = year
    )

  backlog_data <- totals |>
    dplyr::left_join(offense_tooltip, by = "year") |>
    dplyr::mutate(tooltip = paste0(
      "<b>", year, "</b><br>",
      "Unsolved this year: ", backlog_count(incidents_unsolved), "<br>",
      offense_text, "<br>",
      "<b>Total added since ", first_year, ": ", comma(backlog), "</b>"
    ))

  shown <- years[!is.na(totals$incidents_solved)]
  if (length(shown) == 0) {
    stop("No year has a solve rate for ", place,
         ". Add it to states_to_exclude_from_solved_rate_viz.", call. = FALSE)
  }

  ### "Unsolved" sits halfway between the lines at the middle year, or at the
  ### nearest year with a solve rate when the middle falls in a gap
  label_x <- mean(range(years))
  if (!all(c(floor(label_x), ceiling(label_x)) %in% shown)) label_x <- shown[which.min(abs(shown - label_x))]
  mid <- (totals$incidents_reported + totals$incidents_solved) / 2
  gap_label_data <- tibble::tibble(
    year = label_x,
    mid = if (label_x %in% years) mid[years == label_x] else stats::approx(years, mid, xout = label_x)$y
  )

  shown_totals <- dplyr::filter(totals, !is.na(incidents_solved))
  solved_text <- if (nrow(shown_totals) == 1) {
    paste0("Violent crimes solved were ", comma(shown_totals$incidents_solved), " in ", shown_totals$year)
  } else {
    paste0("Violent crimes solved ranged from ", comma(min(shown_totals$incidents_solved)), " to ",
           comma(max(shown_totals$incidents_solved)), " a year")
  }
  desc_trend <- paste0(
    "Line chart with a shaded gap, ", first_year, " to ", last_year, ", for ", place,
    ". Violent crimes reported went from ", comma(dplyr::first(totals$incidents_reported)), " in ",
    first_year, " to ", comma(dplyr::last(totals$incidents_reported)), " in ", last_year,
    ". ", solved_text, ". The shaded area between the two lines ",
    "is the number left unsolved each year. In total, ", comma(dplyr::last(totals$backlog)),
    " violent crimes went unsolved from ", first_year, " through ", last_year, ".",
    if (missing_note != "") paste0(" ", missing_note)
  )

  shares <- backlog_shares(offenses)
  desc_backlog <- paste0(
    "Stacked area chart, ", first_year, " to ", last_year, ", for ", place,
    ". The backlog of unsolved violent crimes added since ", first_year, " reaches ",
    comma(dplyr::last(totals$backlog)), " by the end of ", last_year,
    ". The area is divided by offense. By the end of ", last_year, ", the backlog is ",
    knitr::combine_words(paste(sub(", not broken out$", " combined", tolower(shares$group)), percent(shares$share))),
    ". The chart does not start from zero in real terms: these crimes are added on top of ",
    "an unknown number of unsolved crimes from before ", first_year, ".",
    if (missing_note != "") paste0(" ", missing_note)
  )

  ### value labels above or below each point, and the series name at the line's end
  line_labels <- function(color, above) {
    list(
      list(enabled = TRUE, formatter = compact_point_label,
           verticalAlign = if (above) "bottom" else "top", y = if (above) -6 else 8,
           style = list(color = color, fontSize = "13px", fontWeight = "400", textOutline = "none")),
      list(enabled = TRUE, formatter = last_point_name_label,
           align = "left", verticalAlign = "middle", x = 10, y = 0,
           crop = FALSE, overflow = "allow", allowOverlap = TRUE,
           style = list(color = color, fontSize = "15px", fontWeight = "700", textOutline = "none"))
    )
  }
  point_format <- function(label) list(valueDescriptionFormat = paste0("year: {point.x:.0f}, ", label, ": {point.y:,.0f}"))
  trend_bounds <- chart_bounds(c(0, totals$incidents_reported), expansion = y_expansion, floor = 0)

  ### the shaded gap stacks the unsolved count on an invisible series that
  ### follows the solved line
  trend <- hchart(
    trend_data, "area", hcaes(year, incidents_solved),
    name = "Solved (base of gap)", color = "transparent", fillOpacity = 0,
    lineWidth = 0, stacking = "normal", marker = list(enabled = FALSE),
    enableMouseTracking = FALSE, zIndex = 0, accessibility = list(enabled = FALSE)
  ) |>
    hc_add_series(
      trend_data, "area", hcaes(year, incidents_unsolved),
      name = "Unsolved", color = backlog_colors[["unsolved"]], fillOpacity = 1, lineWidth = 0,
      stacking = "normal", marker = list(enabled = FALSE), enableMouseTracking = FALSE, zIndex = 0,
      accessibility = list(description = "Shaded area showing violent crimes left unsolved each year.",
                           point = point_format("violent crimes unsolved"))
    ) |>
    hc_add_series(
      gap_label_data, "line", hcaes(year, mid),
      name = "Unsolved (label)", lineWidth = 0, marker = list(enabled = FALSE),
      enableMouseTracking = FALSE, zIndex = 1,
      dataLabels = list(enabled = TRUE, format = "Unsolved", align = "center",
                        verticalAlign = "middle", y = 0, allowOverlap = TRUE,
                        style = list(color = "#000000", fontSize = "15px",
                                     fontWeight = "700", textOutline = "none")),
      accessibility = list(enabled = FALSE)
    ) |>
    hc_add_series(
      trend_data, "line", hcaes(year, incidents_reported),
      name = "Reported", color = backlog_colors[["reported"]], lineWidth = 3, zIndex = 2,
      marker = list(symbol = "circle", radius = 4, lineColor = "#FFFFFF", lineWidth = 1.5),
      dataLabels = line_labels(backlog_colors[["reported"]], above = TRUE),
      accessibility = list(description = "Violent crimes reported each year.",
                           point = point_format("violent crimes reported"))
    ) |>
    ### dashes and diamonds set solved apart by more than color
    hc_add_series(
      trend_data, "line", hcaes(year, incidents_solved),
      name = "Solved", color = backlog_colors[["solved"]], lineWidth = 3, dashStyle = "ShortDash", zIndex = 2,
      marker = list(symbol = "diamond", radius = 5, lineColor = "#FFFFFF", lineWidth = 1.5),
      dataLabels = line_labels(backlog_colors[["solved"]], above = FALSE),
      accessibility = list(description = "Violent crimes solved each year.",
                           point = point_format("violent crimes solved"))
    ) |>
    hc_chart_title(paste("Violent crime reported, solved, and unsolved in", place)) |>
    hc_caption(text = caption, style = list(color = site_colors[["text"]])) |>
    hc_legend(enabled = FALSE) |>
    hc_setup() |>
    hc_add_theme(hc_theme_microsite) |>
    ### reversedStacks = FALSE keeps the invisible base at the bottom
    hc_xAxis(tickPositions = years, min = first_year - x_pad, max = last_year + x_pad,
             labels = list(style = list(color = site_colors[["text"]]))) |>
    hc_yAxis(min = trend_bounds[1], max = trend_bounds[2], endOnTick = FALSE, reversedStacks = FALSE,
             labels = list(formatter = compact_axis_labels(), style = list(color = site_colors[["text"]]))) |>
    hc_chart(marginRight = 70) |>
    hc_describe(desc_trend)

  ### one slice per offense, with the slices' numbers in the total line's
  ### tooltip and, for screen readers, in each slice's descriptions
  backlog <- highchart()
  for (g in offense_order) {
    backlog <- backlog |>
      hc_add_series(
        dplyr::filter(offenses, group == g), "area", hcaes(year, backlog),
        name = g, color = slice_colors[[g]], fillOpacity = 1,
        lineWidth = 1, lineColor = "#FFFFFF", stacking = "normal",
        marker = list(enabled = FALSE, states = list(hover = list(enabled = FALSE))),
        enableMouseTracking = FALSE, zIndex = 1,
        accessibility = list(
          description = paste0(g, ": unsolved cases added to the backlog since ", first_year, "."),
          point = list(valueDescriptionFormat = paste0(
            "{point.series.name}, year: {point.x:.0f}, unsolved added since ", first_year, ": {point.y:,.0f}"))
        )
      )
  }

  backlog_bounds <- chart_bounds(c(0, totals$backlog), expansion = y_expansion, floor = 0)
  backlog <- backlog |>
    ### the total line is left out of the legend because the slices add up to it
    hc_add_series(
      backlog_data, "line", hcaes(year, backlog),
      name = paste("Total backlog added since", first_year),
      color = backlog_colors[["total"]], lineWidth = 2, zIndex = 3, showInLegend = FALSE,
      marker = list(enabled = TRUE, symbol = "circle", radius = 4,
                    fillColor = "#000000", lineColor = "#FFFFFF", lineWidth = 1.5),
      dataLabels = list(enabled = TRUE, align = "right", verticalAlign = "bottom", y = -8,
                        formatter = backlog_end_label,
                        style = list(color = "#000000", fontSize = "13px",
                                     fontWeight = "700", textOutline = "none")),
      accessibility = list(
        description = paste0("Total unsolved violent crimes added to the backlog since ",
                             first_year, ", all offenses combined."),
        point = point_format(paste("total unsolved violent crimes added since", first_year))
      )
    ) |>
    hc_chart_title(paste("Backlog of unsolved violent crime in", place)) |>
    hc_chart_subtitle(paste0("Unsolved violent crimes added since ", first_year, ", by offense")) |>
    hc_caption(text = caption) |>
    hc_legend(enabled = TRUE, reversed = FALSE) |>
    hc_setup() |>
    hc_add_theme(hc_theme_microsite) |>
    hc_xAxis(tickPositions = years, min = first_year - x_pad * 0.75, max = last_year + x_pad * 0.75) |>
    ### reversedStacks = FALSE puts aggravated assault at the bottom
    hc_yAxis(min = backlog_bounds[1], max = backlog_bounds[2], endOnTick = FALSE, reversedStacks = FALSE,
             labels = list(formatter = compact_axis_labels(plus = TRUE), useHTML = TRUE)) |>
    hc_chart(events = list(render = backlog_note(first_year))) |>
    hc_tooltip(positioner = backlog_tooltip_position) |>
    hc_describe(desc_backlog)

  list(trend = trend, backlog = backlog)
}

### homicide solve-rate panels by victim and incident characteristic
### note is the caption line above the data source
shr_panels <- list(
  race = list(
    category = "victim_race_eth", title = "Homicide solve rates by race and ethnicity",
    note = "This analysis excludes records where a victim's race and ethnicity is unknown"
  ),
  gender = list(
    category = "victim_sex", title = "Homicide solve rates by gender",
    note = "This analysis excludes records where a victim's gender is unknown"
  ),
  age = list(
    category = "victim_age", title = "Homicide solve rates by age",
    note = "This analysis excludes records where a victim's age is unknown",
    order = c("Under 25", "25 to 34", "35 to 45", "46+")
  ),
  weapon = list(
    category = "weapon", title = "Homicide solve rates by weapon",
    note = "This analysis includes the most common weapons across states in recent years",
    exclude = "Other", sort_desc = TRUE
  ),
  victims = list(
    category = "victim_count", title = "Homicide solve rates by number of victims",
    order = c("Single victim", "Multiple victims")
  )
)

shr_source <- function(years) {
  paste0("FBI UCR Program, Supplementary Homicide Reports (", years, ")")
}

### state bars in the trend charts' state color, region bars in black, like the
### trend charts' U.S. lines
shr_series_colors <- unname(site_colors[c("blue", "text")])

### column chart of solve rates by group
### series names a column that splits the bars into series shown in a legend,
### colored in order by shr_series_colors
shr_rate_chart <- function(data, title, years, caption, categories = NULL, series = NULL) {
  chart <- if (is.null(series)) {
    hchart(data, "column", hcaes(group, clearance_rate),
           accessibility = list(point = list(
             valueDescriptionFormat = "{point.name}: solve rate {point.y:.1f}%"
           )))
  } else {
    hchart(data, "column", hcaes(group, clearance_rate, group = !!rlang::sym(series)),
           accessibility = list(point = list(
             valueDescriptionFormat = "{point.series.name}, {point.name}: solve rate {point.y:.1f}%"
           ))) |>
      hc_colors(shr_series_colors)
  }

  chart <- chart |>
    hc_chart_title(title) |>
    hc_chart_subtitle(years) |>
    hc_caption(text = caption) |>
    hc_yAxis(min = 0, max = 100, endOnTick = FALSE) |>
    hc_legend(enabled = !is.null(series)) |>
    hc_setup() |>
    hc_yAxis(labels = list(format = "{value}%"))

  if (!is.null(categories)) chart <- hc_xAxis(chart, categories = categories)
  chart
}

### x-axis order for an SHR panel, or NULL to keep the data's order
### sort_desc ranks groups by their solve rate pooled across the bars shown in
### all series, so every series shares one order; groups with no bar go last
shr_category_order <- function(data, spec) {
  if (!is.null(spec$order)) return(intersect(spec$order, data$group))
  if (!isTRUE(spec$sort_desc)) return(NULL)
  shown <- if ("clearance_rate" %in% names(data)) !is.na(data$clearance_rate) else TRUE
  ranked <- data[shown, ] |>
    dplyr::summarize(
      rate = sum(`Incidents cleared`) / sum(`Incidents reported`),
      .by = group
    ) |>
    dplyr::arrange(dplyr::desc(rate)) |>
    dplyr::pull(group)
  c(ranked, setdiff(unique(data$group), ranked))
}

### caption line naming SHR bars hidden for few homicides, or NULL
### series names the column whose value labels each hidden bar
shr_hidden_note <- function(data, series = NULL) {
  hidden <- data[is.na(data$clearance_rate), ]
  if (nrow(hidden) == 0) return(NULL)
  label <- as.character(hidden$group)
  if (!is.null(series)) label <- paste0(label, " (", hidden[[series]], ")")
  paste0(
    "Not shown, fewer than ", min_rate_reported, " homicides: ",
    paste0(label, ", ", comma(hidden$`Incidents cleared`), " of ",
           comma(hidden$`Incidents reported`), " solved", collapse = "; ")
  )
}

### one panel from shr_panels
### prep takes a group_cat value and returns grouped solve rates
shr_panel_chart <- function(spec, prep, years, series = NULL) {
  data <- prep(spec$category)
  if (!is.null(spec$exclude)) data <- dplyr::filter(data, !group %in% spec$exclude)

  categories <- shr_category_order(data, spec)
  if (!is.null(categories)) {
    data$group <- factor(data$group, levels = categories)
    data <- dplyr::arrange(data, group)
  }

  hidden_note <- shr_hidden_note(data, series)

  ### with one series, a hidden group's empty slot is dropped; with several,
  ### the slot stays so the other series keeps its bar
  if (is.null(series)) {
    data <- dplyr::filter(data, !is.na(clearance_rate))
    if (!is.null(categories)) categories <- intersect(categories, as.character(data$group))
  }

  caption <- paste(c(spec$note, hidden_note, shr_source(years)), collapse = "<br>")
  shr_rate_chart(data, spec$title, years, caption, categories = categories, series = series)
}

### agency-level page chart colors for solve rates at or above and below a
### comparison rate
solve_rate_colors <- c(above = site_colors[["dark_blue"]], below = site_colors[["orange"]])

### solve rate pills in tables: text and fill colors and the legend's color words,
### by side of the comparison rate; agency_pill_look matches the agency-level
### page's charts
### each text color reaches at least 4.5:1 contrast on its fill
### below pills are filled and above pills are outlined, so the two differ
### without color; the outline is in styles.css
pill_look <- list(
  text = c(above = site_colors[["csg_blue"]], below = site_colors[["text"]]),
  fill = c(above = site_colors[["white"]], below = site_colors[["gray_light"]]),
  name = c(above = "Blue", below = "Black")
)
agency_pill_look <- list(
  text = solve_rate_colors,
  fill = c(above = site_colors[["white"]], below = site_colors[["light_orange"]]),
  name = c(above = "Blue", below = "Orange")
)

### text in a pill styled for one side of the comparison rate
### sr_text adds words that only screen readers announce; title shows on hover
solve_rate_pill <- function(text, side, sr_text = NULL, title = NULL, look = pill_look) {
  paste0(
    '<span class="solve-rate-pill solve-rate-pill-', side,
    '" style="color:', look$text[[side]],
    ";background-color:", look$fill[[side]], '"',
    title_attr(title), ">",
    if (!is.null(sr_text)) paste0('<span class="visually-hidden">', sr_text, "</span>"),
    text, "</span>"
  )
}

### HTML title attribute, or "" when title is NULL
title_attr <- function(title) {
  if (is.null(title)) "" else paste0(' title="', htmltools::htmlEscape(title, attribute = TRUE), '"')
}

### "5 of 8 incidents solved" for a solve-rate cell's hover text, or NULL
solved_count_text <- function(solved, reported) {
  if (length(solved) != 1 || length(reported) != 1 || is.na(solved) || is.na(reported)) return(NULL)
  paste(comma(solved), "of", comma(reported), "incidents solved")
}

### gray cell text for a rate from few incidents, with words that tell screen
### readers why it's gray; blank and missing text stay as they are
small_n_text <- function(text, min_reported = min_rate_reported, title = NULL) {
  if (text %in% c("", na_text)) return(text)
  paste0(
    '<span class="small-n-note"', title_attr(title), ">", text,
    '<span class="visually-hidden"> (fewer than ', min_reported, " incidents)</span></span>"
  )
}

### reactable cell function that formats a value and grays it in rows with
### few incidents; reported holds each row's count in the table's data order
small_n_cell <- function(reported, format, min_reported = min_rate_reported) {
  function(value, index) {
    text <- format(value)
    if (isTRUE(reported[index] < min_reported)) small_n_text(text, min_reported) else text
  }
}

### notes under agency names, keyed by data_flag from R/agency-county-data.R
agency_flag_notes <- c(
  no_clearances = "Reported no solved crimes",
  no_violent_crime = "Reported no violent crime"
)

### agency name cell with a gray note under flagged agencies
### flags holds each row's data_flag in the table's data order
agency_name_cell <- function(flags) {
  function(value, index) {
    name <- if (is.na(value)) "" else htmltools::htmlEscape(value)
    flag <- flags[index]
    if (is.na(flag)) return(name)
    paste0(name, '<br><span class="agency-flag">', agency_flag_notes[[flag]], "</span>")
  }
}

### whole percent for a solve rate, with halves rounded up (0.625 is 63)
solve_rate_percent <- function(x) half_up(x * 100, 1)

### solve rate as table text, e.g., "63%", or a dash when missing
format_solve_rate <- function(x) {
  if (is.na(x)) na_text else paste0(solve_rate_percent(x), "%")
}

### solve rate as page text, e.g., "63%", rounded as in tables
solve_rate_text <- function(x) {
  check_change(x)
  paste0(solve_rate_percent(x), "%")
}

### "above" or "below" for a solve rate against a comparison rate, or NA
### both are compared as the whole percents the cell and header show
solve_rate_side <- function(value, rate) {
  if (is.na(value) || is.na(rate)) return(NA_character_)
  if (solve_rate_percent(value) >= solve_rate_percent(rate)) "above" else "below"
}

### solve rate column with each rate in a pill tinted against a comparison rate
### the comparison rate shows in the footer; rates without one show as plain text
### reported and solved hold each row's counts in the table's data order; with
### them, cells show the counts on hover, and rates from fewer than
### min_reported incidents show as gray text without a pill
### index is unused without reported, so tests can call cell(value)
solve_rate_column <- function(rate, reported = NULL, solved = NULL,
                              min_reported = min_rate_reported, look = pill_look) {
  sr_text <- c(above = "at or above, ", below = "below, ")
  colDef(
    name = "Solve rate",
    html = TRUE,
    footer = format_solve_rate(rate),
    cell = function(value, index) {
      text <- format_solve_rate(value)
      n <- if (is.null(reported)) NA else reported[index]
      title <- if (is.na(value) || is.null(solved)) NULL else solved_count_text(solved[index], n)
      if (isTRUE(n < min_reported)) return(small_n_text(text, min_reported, title))
      side <- solve_rate_side(value, rate)
      if (is.na(side)) text else solve_rate_pill(text, side, sr_text[[side]], title, look)
    }
  )
}

### legend line for a solve-rate table, e.g., "[Black] indicates ..."
solve_rate_legend <- function(side, text, look = pill_look) {
  paste(solve_rate_pill(look$name[[side]], side, look = look), text)
}

### violent offenses in table column order, named by snake_case offense
table_offenses <- c(
  aggravated_assault = "Aggravated assault",
  homicide = "Homicide",
  rape = "Rape",
  robbery = "Robbery"
)

### an offense's per-100k and solve rate column names
offense_pair <- function(offense) paste0(c("n_reported_rate_", "solved_rate_"), offense)

### every offense's column names in table order, for selecting table data
offense_column_names <- function(offenses = table_offenses) {
  unlist(lapply(names(offenses), offense_pair))
}

### per-100k and solve rate columns for each offense, in pairs
### columns are n_reported_rate_<offense> and solved_rate_<offense>
### rates is named by offense and holds the comparison solve rates
### crime_rates, when given, is named by offense and holds the comparison
### rates per 100k, which show in the footer beside the solve rates
### counts, when given, is the table's data with n_reported_<offense> and
### n_solved_<offense> columns
offense_columns <- function(rates, crime_rates = NULL, offenses = table_offenses,
                            counts = NULL, look = pill_look) {
  columns <- purrr::imap(offenses, \(label, offense) {
    rate_cell <- if (offense == "homicide") homicide_rate_100k_cell else rate_100k_cell
    footer <- if (!is.null(crime_rates)) rate_cell(unname(crime_rates[offense]))
    list(
      colDef(name = "Per 100k", cell = rate_cell, footer = footer),
      solve_rate_column(
        rates[[offense]],
        reported = counts[[paste0("n_reported_", offense)]],
        solved = counts[[paste0("n_solved_", offense)]],
        look = look
      )
    ) |>
      rlang::set_names(offense_pair(offense))
  })
  purrr::list_flatten(unname(columns))
}

### one header group per offense over its offense_columns() pair
offense_column_groups <- function(offenses = table_offenses) {
  purrr::imap(offenses, \(label, offense) colGroup(name = label, columns = offense_pair(offense))) |>
    unname()
}

### label for a state's total row, e.g., "NY state total" or "DC total"
state_total_label <- function(abbr) {
  if (abbr == "DC") "DC total" else paste(abbr, "state total")
}

### minimum column widths, in pixels, shared by every table
table_widths <- list(name = 200, county = 130, population = 120, number = 100)

### first column with the row names, kept in view while the table scrolls
### footer labels the total row, e.g., "U.S. total"
### a right border sets off the sticky column
sticky_name_column <- function(name, footer = NULL, ...) {
  border <- list(borderRight = paste("1px solid", site_colors[["grid"]]))
  colDef(
    name = name, footer = footer, minWidth = table_widths$name, sticky = "left",
    style = border, headerStyle = border, footerStyle = border, ...
  )
}

### fonts and header styles live in the theme, so column styles add to them
### tabular figures give every digit the same width, so numbers line up in columns
reactable_theme <- reactableTheme(
  style = list(fontFamily = paste(default_fonts, collapse = ", "),
               fontVariantNumeric = "tabular-nums"),
  headerStyle = list(fontWeight = 700),
  groupHeaderStyle = list(fontWeight = 700),
  footerStyle = list(fontWeight = 700)
)

### default table cell: whole numbers with commas, escaped text, or the missing-value dash
default_cell <- function(value, ...) {
  if (is.na(value)) return(na_text)
  if (is.numeric(value)) comma(value) else htmltools::htmlEscape(value)
}

### cells render as HTML so missing values can carry screen reader text
### missing values sort last in both directions
reactable_template <- function(df, sort_col = "rate", ...) {
  reactable(
    df,
    highlight = TRUE,
    searchable = TRUE,
    defaultSorted = sort_col,
    showPageSizeOptions	= TRUE,
    pageSizeOptions = c(10, 25, 100),
    theme = reactable_theme,
    defaultColDef = colDef(
      minWidth = table_widths$number,
      vAlign = "center",
      headerVAlign = "bottom",
      html = TRUE,
      sortNALast = TRUE,
      cell = default_cell
    ),
    ...
  )
}

### signed whole number for table cells, e.g., "+3", "-5" or "0"
### missing values show as a dash
format_signed <- function(value, suffix = "") {
  if (is.na(value)) return(na_text)
  rounded <- half_up(value, 1)
  sign <- if (rounded > 0) "+" else ""
  paste0(sign, rounded, suffix)
}

### reactable cell renderers take only the value
add_plus_sign_percent_change <- function(value) format_signed(value, "%")
add_plus_sign_percent_point_change <- function(value) format_signed(value)

### percent change in x from year `from` to year `to`
### stops unless each year appears exactly once, so a missing year can't read as no change
pct_change_between <- function(x, year, from, to) {
  for (y in c(from, to)) {
    if (sum(year == y, na.rm = TRUE) != 1) {
      stop("Expected one ", y, " value for a percent change, found ", sum(year == y, na.rm = TRUE), call. = FALSE)
    }
  }
  (x[year %in% to] - x[year %in% from]) / x[year %in% from]
}

### text helpers stop on missing input, so the failed page shows in the render log
check_change <- function(x) {
  if (length(x) != 1 || !is.finite(x)) {
    stop("Expected one finite change value, got ", deparse(x), call. = FALSE)
  }
}

### changes within half a percent or point read as about the same
is_about_same <- function(x) abs(x) <= 0.005

### compare a change for text, e.g., "4% lower than"
### x is a proportion; unit "point" reads x as a percentage point change
change_phrase <- function(x, unit = c("percent", "point")) {
  check_change(x)
  unit <- match.arg(unit)
  if (is_about_same(x)) return("nearly the same as")

  amount <- comma(abs(x) * 100, 1)
  size <- if (unit == "percent") {
    paste0(amount, "%")
  } else if (amount == "1") {
    paste(amount, "percentage point")
  } else {
    paste(amount, "percentage points")
  }
  paste(size, if (x > 0) "higher than" else "lower than")
}

### "increased" or "decreased" for a numeric change; zero reads as "increased"
change_direction <- function(x, increase = "increased", decrease = "decreased") {
  check_change(x)
  if (x >= 0) increase else decrease
}

### describe a percent change, e.g., "increased by 18%" or "stayed about the same"
change_by <- function(x) {
  check_change(x)
  if (is_about_same(x)) return("stayed about the same")
  paste0(change_direction(x), " by ", comma(abs(x) * 100, 1), "%")
}

### create function to clean up and visualize SHR data
### this function will prepare a df for plotting -- grouping by
### varying incident or demographic characteristics
### df is fbi_shr_state.rds from Public_Data_Library; cat is a group_cat value
### pools years from first_year on, leaving out shr_skip_years, and excludes unknown values
function_shr_grouping_for_national_plot <- function(df, cat, first_year){

  df |>
    filter(
      geo_abbr == "US",
      group_cat == cat,
      group != "Unknown",
      year >= first_year,
      !year %in% shr_skip_years
    ) |>
    summarize(n = sum(n), .by = c(group, indicator)) |>
    pivot_wider(names_from = indicator, values_from = n) |>
    mutate(
      clearance_rate = `Incidents cleared` / `Incidents reported` * 100,
      tooltip = shr_tooltip("United States", group, clearance_rate,
                            `Incidents cleared`, `Incidents reported`)
    ) |>
    hide_small_shr_groups()

}

### SHR bar tooltip with the solve rate and the counts behind it
shr_tooltip <- function(label, group, rate, cleared, reported) {
  paste0(
    "<b>", label, " – ", group, "</b><br>",
    "Solve rate: ", percent(rate / 100, accuracy = 1), "<br>",
    "Homicides solved: ", comma(cleared), " of ", comma(reported)
  )
}

### blank solve rates from fewer than min_reported homicides, so their bars drop
hide_small_shr_groups <- function(data, min_reported = min_rate_reported) {
  mutate(data, clearance_rate = if_else(`Incidents reported` < min_reported, NA_real_, clearance_rate))
}

function_shr_grouping_for_state_plot <- function(df, cat, state_abbr,
                                                 region_abbr, first_year,
                                                 region_label = "Other region states",
                                                 state_label = state_abbr) {
  df |>
    filter(
      geo_abbr %in% c(state_abbr, region_abbr),
      group_cat == cat,
      !group %in% c("Unknown", "Missing"),
      year >= first_year,
      !year %in% shr_skip_years
    ) |>
    mutate(group_for_plot = if_else(geo_abbr == state_abbr, state_label, region_label)) |>
    summarize(n = sum(n, na.rm = TRUE), .by = c(group_for_plot, group, indicator)) |>
    pivot_wider(names_from = indicator, values_from = n) |>
    filter(!is.na(`Incidents reported`), `Incidents reported` > 0,
           !is.na(`Incidents cleared`)) |>
    mutate(
      group_for_plot = factor(group_for_plot, levels = c(state_label, region_label)),
      clearance_rate = `Incidents cleared` / `Incidents reported` * 100,
      tooltip = shr_tooltip(group_for_plot, group, clearance_rate,
                            `Incidents cleared`, `Incidents reported`)
    ) |>
    hide_small_shr_groups() |>
    arrange(group_for_plot, group)
}

## city agency comparisons on the agency-level page

### caption source text; charts append the year
agency_chart_caption <-"FBI UCR Program, agency crime and clearance data,"

### agency rows for one offense with shown rates, highest solve rate first, with
### each rate's side of us_rate, its color and a tooltip
### long is city_solve_long() output from R/page-data.R; with its state
### benchmarks, tooltips also give the agency's state rates
agency_chart_rows <- function(long, offense, us_rate) {
  label <- if (offense == total_label) "Violent" else offense
  homicide <- offense == "Homicide"
  if (!"state_solve_rate" %in% names(long)) long$state_solve_rate <- NA_real_
  if (!"state_crime_rate" %in% names(long)) long$state_crime_rate <- NA_real_
  long |>
    dplyr::filter(.data$offense == .env$offense, shown) |>
    dplyr::arrange(dplyr::desc(solved_rate)) |>
    dplyr::mutate(
      solve_pct = solve_rate_percent(solved_rate),
      state_pct = solve_rate_percent(state_solve_rate),
      side = purrr::map_chr(solved_rate, solve_rate_side, rate = us_rate),
      color = unname(solve_rate_colors[side]),
      rate_label = format_rate_100k(n_reported_rate, homicide),
      tooltip = paste0(
        "<b>", htmltools::htmlEscape(agency_name), " (", state_abbr, ")</b><br>",
        "Solve rate: ", solve_pct, "%",
        dplyr::if_else(is.na(state_pct), "", paste0(" (", state_abbr, " ", state_pct, "%)")), "<br>",
        comma(n_solved), " of ", comma(n_reported), " incidents solved<br>",
        label, " incidents per 100k: ", rate_label,
        dplyr::if_else(is.na(state_crime_rate), "",
                       paste0(" (", state_abbr, " ", format_rate_100k(state_crime_rate, homicide), ")")), "<br>",
        "Population served: ", comma(population)
      )
    )
}

### legend name and marker for each agency's state rate on the thin-bar charts
state_marker_name <- "State rate"
state_marker <- list(symbol = "diamond", radius = 4.5, fillColor = site_colors[["white"]],
                     lineColor = site_colors[["text"]], lineWidth = 1.5)

### a series of diamonds at each agency's state value, drawn over the bars
### x is each row's position, y the state value with NA where it's hidden,
### and tooltip the hover text; description is the screen reader point format
state_marker_series <- function(x, y, tooltip, description) {
  keep <- !is.na(y)
  points <- purrr::pmap(list(x[keep], y[keep], tooltip[keep]), \(x, y, tooltip) list(x = x, y = y, tooltip = tooltip))
  list(list(
    name = state_marker_name, type = "scatter", data = points, color = site_colors[["text"]],
    marker = state_marker, zIndex = 6,
    accessibility = list(point = list(valueDescriptionFormat = description))
  ))
}

### hover text for a state marker, e.g., "Washington" and "Solve rate: 40%"
state_marker_tooltip <- function(abbr, text) {
  paste0("<b>", state_name_from_abbr(abbr), "</b><br>", text)
}

### subtitle note for agencies left out of an offense's charts for few incidents, or ""
agency_left_out_note <- function(long, offense) {
  n <- sum(long$offense == offense & !long$shown)
  if (n == 0) return("")
  paste0(" Leaves out ", n, if (n == 1) " agency" else " agencies", " with fewer than ",
         min_rate_reported, " incidents.")
}

### legend names for agency chart series, by side of the U.S. rate
agency_side_names <- c(above = "At or above the U.S. rate", below = "Below the U.S. rate")

### one series per side, so the legend explains the colors
### points is a list of point options and side holds each point's side
agency_side_series <- function(points, side, type, names = agency_side_names, ...) {
  purrr::map(c("above", "below"), \(s) list(
    name = names[[s]], type = type, color = solve_rate_colors[[s]],
    data = points[side == s], ...
  ))
}

### dashed reference line labeled with the U.S. value
us_plot_line <- function(value, label, ...) {
  list(list(
    value = value, color = site_colors[["dark_gray"]], width = 1.5, dashStyle = "Dash", zIndex = 5,
    label = list(
      text = label, rotation = 0, ...,
      style = list(color = site_colors[["dark_gray"]], fontWeight = 700, fontSize = "12px")
    )
  ))
}

### axis top for solve rates, past 100% when a year clears older cases
solve_pct_max <- function(pct) max(100, ceiling(max(pct) / 10) * 10)

### widget height in pixels; unlike hc_size(), it leaves the chart height to
### Highcharts, which fills the widget, because the rendered page can draw the
### widget shorter than asked and a fixed chart height then clips the caption
hc_widget_height <- function(chart, height) {
  chart$height <- height
  chart
}

### settings shared by the thin-bar and dot charts, one row of 13px per agency,
### plus an empty top row that holds the U.S. line's label; inverted, so
### dot-only charts also run their rows down the page
### categories label the rows; description is the screen reader point format
thin_bar_chart <- function(series, categories, description) {
  highchart() |>
    hc_add_series_list(series) |>
    hc_setup() |>
    hc_chart(inverted = TRUE) |>
    hc_widget_height((length(categories) + 1) * 13 + 200) |>
    hc_xAxis(
      categories = categories, title = list(text = NULL), min = -1,
      labels = list(
        step = 1, y = NULL, style = list(fontSize = "11px"),
        formatter = JS("function() { return typeof this.value === 'string' ? this.value : ''; }")
      )
    ) |>
    hc_plotOptions(bar = list(
      grouping = FALSE, pointWidth = 7, borderWidth = 0,
      accessibility = list(point = list(valueDescriptionFormat = description))
    ))
}

### thin horizontal bars of every agency's solve rate for one offense, highest
### first, colored against us_rate, with a diamond at each agency's state rate
### and a dashed U.S. line
agency_solve_bar_chart <- function(long, offense, us_rate, title, year) {
  rows <- agency_chart_rows(long, offense, us_rate)
  x <- seq_len(nrow(rows)) - 1
  points <- purrr::pmap(list(x, rows$solve_pct, rows$tooltip), \(x, y, tooltip) list(x = x, y = y, tooltip = tooltip))
  states <- state_marker_series(
    x, rows$state_pct, state_marker_tooltip(rows$state_abbr, paste0("State solve rate: ", rows$state_pct, "%")),
    "{point.category}, state solve rate: {point.y}%"
  )
  us_pct <- solve_rate_percent(us_rate)

  thin_bar_chart(
    c(agency_side_series(points, rows$side, "bar"), states), rows$agency_label,
    "{point.category}, solve rate: {point.y}%"
  ) |>
    hc_chart_title(title) |>
    hc_chart_subtitle(paste0("Percentage of incidents solved, ", year, ". Diamonds mark each agency's state rate.",
                              agency_left_out_note(long, offense))) |>
    hc_caption(text = paste(agency_chart_caption, year)) |>
    hc_yAxis(
      min = 0, max = solve_pct_max(c(rows$solve_pct, rows$state_pct[!is.na(rows$state_pct)])),
      tickInterval = 20, endOnTick = FALSE,
      opposite = TRUE, labels = list(format = "{value}%"),
      plotLines = us_plot_line(us_pct, paste0("U.S. ", us_pct, "%"), x = 4, y = 14)
    )
}

### one bubble per agency, crime rate per 100k against solve rate for one
### offense, sized by population served and colored against us_rate, with
### dashed U.S. lines on both axes; largest agencies first so small ones draw on top
agency_solve_scatter <- function(long, offense, us_rate, us_crime_rate, title, year) {
  rows <- agency_chart_rows(long, offense, us_rate) |> dplyr::arrange(dplyr::desc(population))
  points <- purrr::pmap(
    list(rows$n_reported_rate, rows$solve_pct, rows$population, rows$tooltip, rows$agency_label, rows$rate_label),
    \(x, y, z, tooltip, name, rate_label) list(x = x, y = y, z = z, tooltip = tooltip, name = name, rate_label = rate_label)
  )
  us_pct <- solve_rate_percent(us_rate)
  x_label <- if (offense == total_label) "Violent incidents" else paste(offense, "incidents")
  marker <- list(symbol = "circle", fillOpacity = 0.75, lineColor = site_colors[["white"]], lineWidth = 1)
  ### one size scale across offenses, from every agency in long
  z_max <- max(long$population)

  highchart() |>
    hc_add_series_list(agency_side_series(points, rows$side, "bubble", marker = marker)) |>
    hc_chart_title(title) |>
    hc_chart_subtitle(paste0(x_label, " per 100,000 residents and percentage solved, ", year,
                              ". Circle size shows population served.", agency_left_out_note(long, offense))) |>
    hc_caption(text = paste(agency_chart_caption, year)) |>
    hc_setup() |>
    hc_xAxis(
      min = 0, gridLineWidth = 1, title = list(text = paste(x_label, "per 100k")),
      labels = list(format = "{value:,.0f}", y = NULL),
      plotLines = us_plot_line(
        us_crime_rate, paste("U.S.", format_rate_100k(us_crime_rate, offense == "Homicide")), x = 4, y = 14
      )
    ) |>
    hc_yAxis(
      min = 0, max = solve_pct_max(rows$solve_pct), endOnTick = FALSE,
      title = list(text = "Solve rate"), labels = list(format = "{value}%"),
      plotLines = us_plot_line(us_pct, paste0("U.S. ", us_pct, "%"), align = "right", x = -4, y = -6)
    ) |>
    hc_plotOptions(bubble = list(
      sizeBy = "area", zMin = 0, zMax = z_max, minSize = 6, maxSize = 40,
      accessibility = list(point = list(valueDescriptionFormat = paste0(
        "{point.name}, ", tolower(x_label), " per 100k: {point.rate_label}, solve rate: {point.y}%, ",
        "population served: {point.z:,.0f}"
      )))
    )) |>
    hc_legend(bubbleLegend = list(
      enabled = TRUE, minSize = 6, maxSize = 40,
      ranges = purrr::map(unique(c(1e6, max(1e6, floor(z_max / 1e6) * 1e6))), \(v) list(value = v)),
      labels = list(format = "{value:,.0f}"), color = site_colors[["grid"]],
      borderColor = site_colors[["dark_gray"]], connectorColor = site_colors[["dark_gray"]]
    )) |>
    hc_widget_height(600)
}

### legend names for the change chart, which colors gains like rates at or
### above the U.S. and losses like rates below it
agency_change_names <- c(above = "Solve rate rose", below = "Solve rate fell or held steady")

### thin bars of each agency's change in violent crime solve rate since
### base_year, in points, for agencies with full reporting and at least
### min_rate_reported incidents in both years, with a diamond at each agency's
### state change when rows has state_solve_change; us_change is in points
agency_solve_change_chart <- function(rows, us_change, title, base_year, year) {
  changes <- agency_change_rows(rows, base_year, year)
  x <- seq_len(nrow(changes)) - 1
  points <- purrr::pmap(
    list(x, changes$change, changes$tooltip, changes$change_label),
    \(x, y, tooltip, label) list(x = x, y = y, tooltip = tooltip, change_label = label)
  )
  state_change <- half_up(changes$state_solve_change, 1)
  states <- state_marker_series(
    x, state_change,
    state_marker_tooltip(changes$state_abbr, paste0(
      "Change in state solve rate: ", purrr::map_chr(state_change, format_signed), " points"
    )),
    "{point.category}, state change: {point.y} points"
  )
  left_out <- nrow(rows) - nrow(changes)
  extent <- ceiling(max(abs(c(changes$change, state_change, us_change)), na.rm = TRUE) / 10) * 10

  thin_bar_chart(
    c(agency_side_series(points, changes$side, "bar", names = agency_change_names), states),
    changes$agency_label, "{point.category}, change: {point.change_label} points"
  ) |>
    hc_chart_title(title) |>
    hc_chart_subtitle(paste0(
      "Percentage point change in violent crime solve rate, ", base_year, "–", year, ".",
      " Diamonds mark each agency's state change.",
      if (left_out > 0) paste0(" Leaves out ", left_out, if (left_out == 1) " agency" else " agencies", " without full reporting or with fewer than ",
                               min_rate_reported, " incidents in either year.")
    )) |>
    hc_caption(text = paste(agency_chart_caption, base_year, "and", year)) |>
    hc_yAxis(
      min = -extent, max = extent, tickInterval = 10, opposite = TRUE,
      labels = list(format = "{value:+,.0f}"),
      plotLines = c(
        list(list(value = 0, color = site_colors[["baseline"]], width = 1, zIndex = 4)),
        us_plot_line(us_change, paste("U.S.", format_signed(us_change)), x = 4, y = 14)
      )
    )
}

### agencies with a change the change chart shows, largest gain first
### rows may carry state_solve_change, the state's change in points
agency_change_rows <- function(rows, base_year, year) {
  if (!"state_solve_change" %in% names(rows)) rows$state_solve_change <- NA_real_
  rows |>
    dplyr::filter(!is.na(solved_rate_change), pmin(n_reported, n_reported_base) >= min_rate_reported) |>
    dplyr::arrange(dplyr::desc(solved_rate_change)) |>
    dplyr::mutate(
      change = half_up(solved_rate_change, 1),
      side = dplyr::if_else(change > 0, "above", "below"),
      change_label = purrr::map_chr(change, format_signed),
      tooltip = paste0(
        "<b>", htmltools::htmlEscape(agency_name), " (", state_abbr, ")</b><br>",
        "Change in solve rate: ", change_label, " points",
        dplyr::if_else(is.na(state_solve_change), "", paste0(
          " (", state_abbr, " ", purrr::map_chr(half_up(state_solve_change, 1), format_signed), ")"
        )), "<br>",
        "Solve rate (", year, "): ", solve_rate_percent(solved_rate), "%<br>",
        "Solve rate (", base_year, "): ", solve_rate_percent(solved_rate - solved_rate_change / 100), "%"
      )
    )
}

### "21 percent (Columbus Police Department, OH) to 69 percent (New York City
### Police Department, NY)" for the lowest and highest shown rates of an offense
agency_range_text <- function(long, offense) {
  rows <- dplyr::filter(long, .data$offense == .env$offense, shown)
  if (nrow(rows) == 0) stop("No agency has a shown ", offense, " solve rate", call. = FALSE)
  pick <- function(i) {
    paste0(solve_rate_text(rows$solved_rate[i]), " (", rows$agency_name[i], ", ", rows$state_abbr[i], ")")
  }
  paste(pick(which.min(rows$solved_rate)), "to", pick(which.max(rows$solved_rate)))
}

### count of agencies whose shown rate for an offense is below us_rate, as the charts compare them
agencies_below <- function(long, offense, us_rate) {
  sum(agency_chart_rows(long, offense, us_rate)$side == "below")
}

### scatter marker for the agency dot charts
agency_dot_marker <- list(radius = 4.5, symbol = "circle", lineColor = site_colors[["white"]], lineWidth = 1)

## agency against its state

### legend names for the dumbbell chart's agency dots
state_gap_names <- c(above = "At or above its state's rate", below = "Below its state's rate")

### agency rows for one offense with a state rate, largest gain over the state first
state_gap_rows <- function(long, offense, us_rate) {
  agency_chart_rows(long, offense, us_rate) |>
    dplyr::filter(!is.na(state_pct)) |>
    dplyr::mutate(
      gap = solve_pct - state_pct,
      state_side = dplyr::if_else(gap >= 0, "above", "below"),
      tooltip = paste0(tooltip, "<br>Difference from ", state_abbr, ": ",
                       purrr::map_chr(gap, format_signed), " points")
    ) |>
    dplyr::arrange(dplyr::desc(gap), dplyr::desc(solve_pct))
}

### one row per agency with a dot at its solve rate, a diamond at its state's
### rate and a line between them, sorted by the difference
agency_state_dumbbell <- function(long, offense, us_rate, title, year) {
  rows <- state_gap_rows(long, offense, us_rate)
  x <- seq_len(nrow(rows)) - 1
  links <- list(list(
    type = "columnrange", name = "Difference", pointWidth = 2, color = site_colors[["baseline"]],
    data = purrr::pmap(list(x, pmin(rows$solve_pct, rows$state_pct), pmax(rows$solve_pct, rows$state_pct)),
                       \(x, low, high) list(x = x, low = low, high = high)),
    enableMouseTracking = FALSE, showInLegend = FALSE, accessibility = list(enabled = FALSE)
  ))
  points <- purrr::pmap(list(x, rows$solve_pct, rows$tooltip), \(x, y, tooltip) list(x = x, y = y, tooltip = tooltip))
  dots <- purrr::map(c("above", "below"), \(s) list(
    name = state_gap_names[[s]], type = "scatter", color = solve_rate_colors[[s]], marker = agency_dot_marker,
    data = points[rows$state_side == s], zIndex = 5,
    accessibility = list(point = list(valueDescriptionFormat = "{point.category}, solve rate: {point.y}%"))
  ))
  states <- state_marker_series(
    x, rows$state_pct, state_marker_tooltip(rows$state_abbr, paste0("State solve rate: ", rows$state_pct, "%")),
    "{point.category}, state solve rate: {point.y}%"
  )
  us_pct <- solve_rate_percent(us_rate)

  thin_bar_chart(c(links, dots, states), rows$agency_label, "{point.category}, solve rate: {point.y}%") |>
    hc_chart_title(title) |>
    hc_chart_subtitle(paste0(
      "Percentage of incidents solved by the agency (dot) and its state (diamond), ", year,
      ". Sorted by the difference.", agency_left_out_note(long, offense)
    )) |>
    hc_caption(text = paste(agency_chart_caption, year, "and state crime estimates")) |>
    hc_yAxis(
      min = 0, max = solve_pct_max(c(rows$solve_pct, rows$state_pct)), tickInterval = 20, endOnTick = FALSE,
      opposite = TRUE, labels = list(format = "{value}%"),
      plotLines = us_plot_line(us_pct, paste0("U.S. ", us_pct, "%"), x = 4, y = 14)
    )
}

### count of agencies at or above their state's rate for an offense
agencies_above_state <- function(long, offense, us_rate) {
  rows <- state_gap_rows(long, offense, us_rate)
  c(above = sum(rows$state_side == "above"), n = nrow(rows))
}

## clearance outcomes from NIBRS incidents

### lowercase noun for an offense in chart text, e.g., "violent crime incidents"
clearance_noun <- function(offense) {
  if (offense == total_label) "violent crime" else stringr::str_to_lower(offense)
}

### legend names and colors for each incident outcome, in stacking order
clearance_outcome_names <- c(arrest = "Solved by arrest", exceptional = "Solved by exceptional means",
                             not_cleared = "Not solved")
### the solve-rate bar colors, blue for arrests and orange for exceptional means
clearance_outcome_colors <- c(arrest = solve_rate_colors[["above"]], exceptional = solve_rate_colors[["below"]],
                              not_cleared = site_colors[["pale_blue"]])

### page text naming an outcome's color, in bold in that color; light blue is too
### pale for text on white, so not_cleared is dark text on a light blue highlight
clearance_outcome_color_text <- function(outcome, text) {
  style <- if (outcome == "not_cleared") {
    paste0("color:", site_colors[["text"]], ";background-color:", clearance_outcome_colors[[outcome]],
           ";padding:0 0.25em;border-radius:3px")
  } else {
    paste0("color:", clearance_outcome_colors[[outcome]])
  }
  paste0('<span style="font-weight:600;', style, '">', text, "</span>")
}

### hover text lines for an agency's exceptional clearances by reason, e.g.,
### "Prosecution declined: 47"; reasons is a one-row frame of n_exceptional_* counts
clearance_reason_lines <- function(reasons) {
  counts <- unlist(reasons)
  counts <- sort(counts[!is.na(counts) & counts > 0], decreasing = TRUE)
  if (length(counts) == 0) return("")
  labels <- stringr::str_to_sentence(stringr::str_replace_all(
    stringr::str_remove(names(counts), "^n_exceptional_"), "_", " "
  ))
  paste0("<br>&nbsp;&nbsp;", labels, ": ", comma(counts), collapse = "")
}

### one row per agency with at least min_reported incidents of offense, with
### each outcome's share in percent, sorted by sort_by ("cleared", "exceptional"
### or "arrest"), highest first, and hover text
### df is data/nibrs_clearance_<year>.csv from R/download-nibrs-clearance.R
clearance_rows <- function(df, offense, sort_by, min_reported = min_rate_reported) {
  sort_by <- match.arg(sort_by, c("cleared", "exceptional", "arrest"))
  df <- dplyr::filter(df, .data$offense == .env$offense, n_incidents >= min_reported)
  reasons <- dplyr::select(df, dplyr::starts_with("n_exceptional_"))
  noun <- clearance_noun(offense)
  df |>
    dplyr::mutate(
      pct_arrest = n_arrest / n_incidents * 100,
      pct_exceptional = n_exceptional / n_incidents * 100,
      pct_not_cleared = n_not_cleared / n_incidents * 100,
      pct_cleared = pct_arrest + pct_exceptional,
      reason_lines = purrr::map_chr(seq_len(nrow(reasons)), \(i) clearance_reason_lines(reasons[i, ])),
      tooltip = paste0(
        "<b>", htmltools::htmlEscape(agency_name), "</b><br>",
        comma(n_incidents), " ", noun, " incidents<br>",
        "Solved: ", round(pct_cleared), "% (", comma(n_arrest + n_exceptional), ")<br>",
        clearance_outcome_names[["arrest"]], ": ", round(pct_arrest), "% (", comma(n_arrest), ")<br>",
        clearance_outcome_names[["exceptional"]], ": ", round(pct_exceptional), "% (", comma(n_exceptional), ")",
        reason_lines, "<br>",
        clearance_outcome_names[["not_cleared"]], ": ", round(pct_not_cleared), "% (", comma(n_not_cleared), ")<br>",
        "Population served: ", comma(population)
      )
    ) |>
    dplyr::arrange(dplyr::desc(.data[[paste0("pct_", sort_by)]]), dplyr::desc(pct_cleared))
}

### one 100% bar per agency split into arrest, exceptional and not cleared, in
### the order clearance_rows() sorts them; row height, bar width, labels and
### axis follow thin_bar_chart() so the bars match the page's other agency charts
clearance_chart <- function(df, offense, sort_by, title, year) {
  rows <- clearance_rows(df, offense, sort_by)
  series <- purrr::map(names(clearance_outcome_names), \(outcome) list(
    name = clearance_outcome_names[[outcome]], type = "bar", color = clearance_outcome_colors[[outcome]],
    data = purrr::map2(rows[[paste0("pct_", outcome)]], rows$tooltip, \(y, tooltip) list(y = y, tooltip = tooltip))
  ))

  highchart() |>
    hc_add_series_list(series) |>
    hc_setup() |>
    hc_widget_height((nrow(rows) + 1) * 13 + 200) |>
    hc_chart_title(title) |>
    hc_chart_subtitle(paste0("Percentage of ", clearance_noun(offense), " incidents by outcome, ", year,
                              ". Agencies with at least ", min_rate_reported, " incidents.")) |>
    hc_caption(text = paste("FBI NIBRS incident data,", year)) |>
    hc_xAxis(
      categories = paste0(rows$agency_name, " (", rows$state_abbr, ")"), title = list(text = NULL),
      labels = list(step = 1, y = NULL, style = list(fontSize = "11px"))
    ) |>
    hc_yAxis(min = 0, max = 100, tickInterval = 20, endOnTick = FALSE, opposite = TRUE,
             reversedStacks = FALSE, labels = list(format = "{value}%")) |>
    hc_plotOptions(bar = list(
      stacking = "normal", pointWidth = 7, borderWidth = 0,
      accessibility = list(point = list(valueDescriptionFormat = "{point.category}, {series.name}: {point.y:.0f}%"))
    ))
}

## regional panels

### one region's agencies in color over every other agency in gray, crime rate
### per 100k against violent crime solve rate; x_max and y_max are shared so
### the panels compare; long needs csg_region
agency_region_scatter <- function(long, region, us_rate, us_crime_rate, x_max, y_max, year) {
  rows <- agency_chart_rows(long, total_label, us_rate)
  in_region <- rows$csg_region == region
  points <- purrr::pmap(
    list(rows$n_reported_rate, rows$solve_pct, rows$tooltip, rows$agency_label, rows$rate_label),
    \(x, y, tooltip, name, rate_label) list(x = x, y = y, tooltip = tooltip, name = name, rate_label = rate_label)
  )
  background <- list(list(
    name = "Agencies in other regions", type = "scatter", data = points[!in_region],
    color = site_colors[["grid"]], marker = list(radius = 3.5, symbol = "circle"),
    enableMouseTracking = FALSE, accessibility = list(enabled = FALSE), zIndex = 1
  ))
  front <- agency_side_series(points[in_region], rows$side[in_region], "scatter", marker = agency_dot_marker, zIndex = 5)
  us_pct <- solve_rate_percent(us_rate)

  highchart() |>
    hc_add_series_list(c(background, front)) |>
    hc_chart_title(paste(region, "region"), style = list(fontSize = "18px")) |>
    hc_chart_subtitle(paste0(sum(in_region), " departments")) |>
    hc_caption(text = paste(agency_chart_caption, year)) |>
    hc_setup() |>
    hc_xAxis(
      min = 0, max = x_max, gridLineWidth = 1, title = list(text = "Violent incidents per 100k"),
      labels = list(format = "{value:,.0f}", y = NULL),
      plotLines = us_plot_line(us_crime_rate, paste("U.S.", format_rate_100k(us_crime_rate)), x = 4, y = 14)
    ) |>
    hc_yAxis(
      min = 0, max = y_max, endOnTick = FALSE, title = list(text = "Solve rate"),
      labels = list(format = "{value}%"),
      plotLines = us_plot_line(us_pct, paste0("U.S. ", us_pct, "%"), align = "right", x = -4, y = -6)
    ) |>
    hc_plotOptions(scatter = list(accessibility = list(point = list(
      valueDescriptionFormat = "{point.name}, violent incidents per 100k: {point.rate_label}, solve rate: {point.y}%"
    )))) |>
    hc_widget_height(420)
}

### median violent crime solve rate among each region's agencies, as text, e.g.,
### "52 percent in the Eastern region"
region_median_text <- function(long, regions) {
  rows <- dplyr::filter(long, offense == total_label, shown)
  purrr::map_chr(regions, \(r) {
    paste(solve_rate_text(stats::median(rows$solved_rate[rows$csg_region == r])), "in the", r, "region")
  })
}

### Handout charts -------------------------------------------------------------

### state label on a class map: bold abbreviation over its value in regular
### weight, white on dark classes
class_map_label <- JS("function() {
  var color = this.point.dark ? '#FFFFFF' : '#000000';
  return '<span style=\"color:' + color + '\">' + '<b>' + this.point.state_abbr + '</b><br>' + this.point.label + '</span>';
}")

### hex map with one legend class per state group
### data has state_abbr, state_name, class (a name of colors), label (printed
### under the abbreviation) and tooltip; colors are the class fills in legend
### order, and dark_classes get white labels
state_class_map <- function(data, map, colors, title, caption, description, dark_classes = character()) {
  if (!all(data$class %in% names(colors))) stop("Every state needs a class in colors", call. = FALSE)
  data <- dplyr::mutate(data, value = match(class, names(colors)), dark = class %in% dark_classes)
  classes <- purrr::map(seq_along(colors), \(i) list(from = i, to = i, color = unname(colors[i]), name = names(colors)[i]))

  highchart() |>
    hc_add_series_map(
      map = map, df = data, joinBy = c("state_abb", "state_abbr"), value = "value",
      name = title, borderColor = site_colors[["baseline"]], borderWidth = 1,
      dataLabels = list(
        enabled = TRUE, formatter = class_map_label,
        style = list(fontSize = "12px", fontFamily = default_fonts, fontWeight = 400, textOutline = "none")
      ),
      accessibility = list(point = list(valueDescriptionFormat = "{point.state_name}: {point.class}, {point.label}"))
    ) |>
    hc_chart_title(title) |>
    hc_caption(text = caption) |>
    hc_colorAxis(dataClasses = classes) |>
    hc_legend(align = "center", verticalAlign = "bottom", layout = "horizontal",
              symbolRadius = 0, symbolHeight = 14, symbolWidth = 14) |>
    hc_setup() |>
    hc_add_theme(hc_theme_microsite) |>
    hc_plotOptions(series = list(cursor = "default")) |>
    hc_chart(events = list(render = outline_legend_symbols)) |>
    hc_describe(description)
}

### stacked columns of solved and unsolved per period, solved at the bottom,
### with the solve rate inside each solved column; solved is black and unsolved
### white, both with black borders
### df has label, incidents_reported, incidents_solved, incidents_unsolved and pct_solved
period_stacked_chart <- function(df, title, subtitle, caption, description) {
  df <- dplyr::mutate(df, tooltip = paste0(
    "<b>", label, "</b><br>",
    "Violent crimes reported per year: ", comma(incidents_reported), "<br>",
    "Solved per year: ", comma(incidents_solved), "<br>",
    "Unsolved per year: ", comma(incidents_unsolved), "<br>",
    "Solve rate: ", percent(pct_solved)
  ))
  points <- function(y) {
    purrr::pmap(list(y, df$tooltip, percent(df$pct_solved)), \(y, tooltip, rate) list(y = y, tooltip = tooltip, rate = rate))
  }

  highchart() |>
    hc_chart(type = "column") |>
    hc_xAxis(categories = as.character(df$label)) |>
    hc_add_series(
      name = "Solved (solve rate labeled)", data = points(df$incidents_solved), color = site_colors[["text"]],
      dataLabels = list(enabled = TRUE, format = "{point.rate}", inside = TRUE, verticalAlign = "middle",
                        style = list(color = "#FFFFFF", fontSize = "12px", fontWeight = "700", textOutline = "none")),
      accessibility = list(point = list(valueDescriptionFormat = "{xDescription}, solved per year: {point.y:,.0f}, solve rate: {point.rate}"))
    ) |>
    hc_add_series(
      name = "Unsolved", data = points(df$incidents_unsolved), color = site_colors[["white"]],
      accessibility = list(point = list(valueDescriptionFormat = "{xDescription}, unsolved per year: {point.y:,.0f}"))
    ) |>
    hc_plotOptions(column = list(stacking = "normal", borderWidth = 1, borderColor = site_colors[["text"]], groupPadding = 0.08, pointPadding = 0.04)) |>
    hc_chart_title(title) |>
    hc_chart_subtitle(subtitle) |>
    hc_caption(text = caption) |>
    hc_legend(enabled = TRUE, align = "left", verticalAlign = "top") |>
    hc_setup() |>
    hc_add_theme(hc_theme_microsite) |>
    ### reversedStacks = FALSE puts the first series, solved, at the bottom
    hc_yAxis(min = 0, reversedStacks = FALSE, labels = list(formatter = compact_axis_labels())) |>
    hc_chart(events = list(render = outline_legend_symbols)) |>
    hc_describe(description)
}

### corner labels for a scatter split at the U.S. values, as clear x-axis plot
### bands across the whole axis, so Highcharts keeps them inside the plot
### labels run top left, top right, bottom left, bottom right
quadrant_bands <- function(labels, from, to, color = site_colors[["text"]]) {
  corners <- list(c("left", "top"), c("right", "top"), c("left", "bottom"), c("right", "bottom"))
  purrr::map2(labels, corners, \(text, corner) list(
    from = from, to = to, color = "transparent",
    label = list(
      text = text, align = corner[1], verticalAlign = corner[2],
      x = if (corner[1] == "left") 16 else -16, y = if (corner[2] == "top") 18 else -16,
      style = list(color = color, fontSize = "15px", fontWeight = "700")
    )
  ))
}

### bubble radius in pixels as Highcharts draws it when sized by area, from
### zMin 0 and diameters min_size to max_size, so labels can sit outside it
bubble_radius <- function(z, min_size, max_size) {
  ceiling(min_size + sqrt(z / max(z)) * (max_size - min_size)) / 2
}

### bubbles of each state's crime rate (x) and share solved (y, in percent),
### sized by area to its unsolved count, with dashed lines at the U.S. averages
### each state's label sits just right of its bubble
### df has reported_per_100k, solve_pct, unsolved, label and tooltip
state_solve_scatter <- function(df, us_rate, us_solve_pct, title, subtitle, caption, description,
                                min_size = 8, max_size = 48) {
  label_x <- bubble_radius(df$unsolved, min_size, max_size) + 1
  points <- purrr::pmap(
    list(df$reported_per_100k, df$solve_pct, df$unsolved, df$label, df$tooltip, label_x),
    \(x, y, z, name, tooltip, label_x) list(x = x, y = y, z = z, name = name, tooltip = tooltip,
                                            dataLabels = list(x = label_x))
  )
  ### 5 points of headroom above the top gridline keep the top corner labels off the data
  y_range <- c(floor(min(df$solve_pct, us_solve_pct) / 10) * 10, ceiling(max(df$solve_pct, us_solve_pct) / 10) * 10 + 5)
  x_max <- ceiling(max(df$reported_per_100k) / 250) * 250

  highchart() |>
    hc_add_series(
      type = "bubble", name = "States", data = points, color = site_colors[["blue"]],
      marker = list(fillOpacity = 0.3, lineColor = site_colors[["blue"]], lineWidth = 1),
      minSize = min_size, maxSize = max_size, sizeBy = "area", zMin = 0,
      dataLabels = list(enabled = TRUE, format = "{point.name}", align = "left", verticalAlign = "middle",
                        style = list(color = site_colors[["navy"]], fontSize = "11px", fontWeight = "700",
                                     textOutline = "2px #FFFFFF")),
      accessibility = list(point = list(valueDescriptionFormat = paste(
        "{point.name}, violent crimes per 100,000 residents: {point.x:,.0f},",
        "share solved: {point.y:.0f}%, unsolved: {point.z:,.0f}"
      )))
    ) |>
    hc_chart_title(title) |>
    hc_chart_subtitle(subtitle) |>
    hc_caption(text = caption) |>
    hc_legend(enabled = FALSE) |>
    hc_setup() |>
    hc_add_theme(hc_theme_microsite) |>
    hc_xAxis(
      min = 0, max = x_max, tickInterval = 250, gridLineWidth = 1,
      title = list(text = "Violent crimes reported per 100,000 residents per year"),
      labels = list(format = "{value:,.0f}", y = NULL),
      plotLines = us_plot_line(us_rate, "Average U.S. Violent Crime Rate", x = 4, y = 14),
      plotBands = quadrant_bands(
        c("Less Crime, More Solved", "More Crime, More Solved", "Less Crime, Less Solved", "More Crime, Less Solved"),
        0, x_max
      )
    ) |>
    hc_yAxis(
      min = y_range[1], max = y_range[2], tickInterval = 10, startOnTick = FALSE, endOnTick = FALSE,
      title = list(text = "Share of violent crimes solved"), labels = list(format = "{value}%"),
      plotLines = us_plot_line(us_solve_pct, "Average U.S. Solve Rate", align = "right", x = -4, y = -6)
    ) |>
    hc_describe(description)
}

### columns of a rate per period, labeled with one decimal: white with black
### borders, and the last period black
### df has label and rate, in percent
period_rate_chart <- function(df, title, caption, description) {
  n <- nrow(df)
  points <- purrr::map(seq_len(n), \(i) list(
    y = df$rate[i],
    color = if (i == n) site_colors[["text"]] else site_colors[["white"]],
    tooltip = paste0("<b>", df$label[i], "</b><br>Average solve rate: ", sprintf("%.1f%%", df$rate[i]))
  ))

  highchart() |>
    hc_chart(type = "column") |>
    hc_xAxis(categories = as.character(df$label),
             labels = list(autoRotation = FALSE, style = list(fontSize = "12px"))) |>
    hc_add_series(
      name = "Average solve rate", data = points, borderWidth = 1, borderColor = site_colors[["text"]],
      dataLabels = list(enabled = TRUE, format = "{point.y:.1f}%",
                        style = list(color = site_colors[["text"]], fontSize = "12px", fontWeight = "700", textOutline = "none")),
      accessibility = list(point = list(valueDescriptionFormat = "{xDescription}, average solve rate: {point.y:.1f}%"))
    ) |>
    hc_chart_title(title) |>
    hc_caption(text = caption) |>
    hc_legend(enabled = FALSE) |>
    hc_setup() |>
    hc_add_theme(hc_theme_microsite) |>
    ### headroom above the top tick keeps the value labels clear of the bars
    hc_yAxis(min = 0, max = ceiling(max(df$rate) / 10) * 10 + 5, tickInterval = 10, endOnTick = FALSE,
             labels = list(format = "{value}%")) |>
    hc_describe(description)
}

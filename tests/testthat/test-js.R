# The pure functions of the page's own JavaScript, run in V8: those of js/kiadas.js,
# with ECharts (the limits of the axes, and the colour scales of the heatmaps, whose
# legends must match their colours), those that make the data files of the
# download menu (kiadas.downloadFiles in js/download.js), whose files are read back
# here independently of them, and those of the waterfall chart, its columns
# (kiadas.waterfallColumns in js/waterfall.js) and how its radio buttons follow each
# other (kiadas.waterfallFilters in js/filters.js, with stand-ins for them).
# (tests/regression.R tests how the page works in a browser, but only against an
# earlier version of it.) V8 may lack the Hungarian locale, so the labels are only
# checked where that doesn't matter

testthat::local_edition(3)

# A V8 context with ECharts (from echarts4r), js/kiadas.js, js/download.js,
# js/waterfall.js and js/filters.js (which only define functions as they're read), in a
# stand-in for the browser's window and document, and for its TextEncoder and Blob,
# which V8 lacks: the bytes of a string in UTF-8, and a Blob's parts (strings, in
# UTF-8, or bytes) joined as its `bytes`, with its `type`
js_context <- function() cached("js_context", {
  ctx <- V8::v8()
  echarts <- list.files(system.file(package = "echarts4r"), pattern = "^echarts\\.min\\.js$",
                        recursive = TRUE, full.names = TRUE)
  ctx$source(echarts[1])
  ctx$eval("var window = this; window.addEventListener = function() {};
            var document = { readyState: 'complete', addEventListener: function() {} };
            function TextEncoder() {}
            TextEncoder.prototype.encode = function(text) {
              var utf8 = unescape(encodeURIComponent(text));
              return Uint8Array.from(utf8, function(c) { return c.charCodeAt(0); });
            };
            function Blob(parts, options) {
              this.type = (options && options.type) || '';
              this.bytes = [];
              parts.forEach(function(part) {
                var bytes = typeof part === 'string' ? new TextEncoder().encode(part) :
                  ArrayBuffer.isView(part) ?
                    new Uint8Array(part.buffer, part.byteOffset, part.byteLength) :
                    new Uint8Array(part);
                this.bytes = this.bytes.concat(Array.from(bytes));
              }, this);
            }")
  ctx$source(project_file("js", "kiadas.js"))
  ctx$source(project_file("js", "download.js"))
  ctx$source(project_file("js", "waterfall.js"))
  ctx$source(project_file("js", "filters.js"))
  ctx
})

# The value of the JavaScript expression `expr`, in which each `%s` is replaced by the
# JSON of the next of `...`: a single number, string or logical as itself, NULL as
# null, and other vectors (or ones wrapped in I()) as arrays
js <- function(expr, ...) {
  args <- lapply(list(...), \(x) {
    if (is.null(x)) return("null")
    scalar <- is.atomic(x) && length(x) == 1 && !inherits(x, "AsIs")
    if (inherits(x, "AsIs")) x <- unclass(x)
    as.character(jsonlite::toJSON(x, auto_unbox = scalar, digits = NA))
  })
  js_context()$get(do.call(sprintf, c(list(expr), args)))
}

# A scale (as ratio_scale() makes it) as JSON for js(): its max unboxed
scale_json <- function(scale) list(max = jsonlite::unbox(scale$max), ticks = lapply(scale$ticks, \(t) {
  list(position = jsonlite::unbox(t$position), label = jsonlite::unbox(t$label))
}))

# The pieces of a coloring (see divergingColoring() and sequentialColoring()): their
# lower and upper bounds (NA at the ends), in order
bounds <- function(coloring) {
  pieces <- coloring$pieces
  list(gte = if (is.null(pieces$gte)) rep(NA, nrow(pieces)) else pieces$gte,
       lt = if (is.null(pieces$lt)) rep(NA, nrow(pieces)) else pieces$lt)
}

# Whether the pieces `b` (see bounds()) cover the line without gaps, from the first to
# the last, and the index (from 1) of the piece that `value` falls into
contiguous <- function(b) {
  n <- length(b$lt)
  is.na(b$gte[1]) && is.na(b$lt[n]) && all(b$lt[-n] == b$gte[-1]) && !is.unsorted(b$lt[-n])
}
piece_of <- function(b, value) {
  which((is.na(b$gte) | value >= b$gte) & (is.na(b$lt) | value < b$lt))
}

test_that("stackMax() and stackMin() cut off only the overshoots too small to see", {
  skip_if_not_installed("V8")
  stack_max <- \(min, max) js("kiadas.stackMax({min: %s, max: %s})", min, max)
  stack_min <- \(min, max) js("kiadas.stackMin({min: %s, max: %s})", min, max)
  expect_equal(stack_max(0, 100.2), 100)
  expect_equal(stack_max(-10, 100.3), 100)
  expect_null(stack_max(0, 101))
  expect_null(stack_max(0, 99))
  expect_equal(stack_min(-0.2, 100), 0)
  expect_null(stack_min(-5, 100))
  expect_null(stack_min(0, 100))
})

test_that("percentAxisMax() ends the axis at 100% where ECharts would go beyond it", {
  skip_if_not_installed("V8")
  axis_max <- \(stacked, min, max) js("kiadas.percentAxisMax(%s)({min: %s, max: %s})",
                                     stacked, min, max)
  # A step of 30 (ECharts' for a range of 125) would end it at 120
  expect_equal(axis_max(FALSE, -30, 95), 100)
  expect_null(axis_max(FALSE, 0, 50))
  expect_null(axis_max(FALSE, 0, 96))
  # Values beyond 100 are shown, unless stacked and within a hair of it
  expect_null(axis_max(FALSE, 0, 100.2))
  expect_equal(axis_max(TRUE, 0, 100.2), 100)
  expect_null(axis_max(TRUE, 0, 120))
})

test_that("reachOne() takes an end of the axis to 1 only if the values don't reach it", {
  skip_if_not_installed("V8")
  reach <- \(end, min, max) js("kiadas.reachOne(%s)({min: %s, max: %s})", end, min, max)
  expect_equal(reach("min", 1.3, 2.5), 1)
  expect_null(reach("min", 0.6, 1.6))
  expect_null(reach("min", 1, 1.6))
  expect_equal(reach("max", 0.2, 0.8), 1)
  expect_null(reach("max", 0.6, 1.6))
  expect_null(reach("max", 0.6, 1))
  # Without values (as with every line switched off), ECharts' own
  expect_null(js("kiadas.reachOne('min')({min: Infinity, max: -Infinity})"))
  expect_null(js("kiadas.reachOne('max')({min: Infinity, max: -Infinity})"))
})

test_that("ratioTicks() puts round ratios on the log axis, three in each doubling if they fit", {
  skip_if_not_installed("V8")
  ticks <- \(min, max, count = NULL) js("kiadas.ratioTicks(%s, %s, %s)", min, max, count)
  # As of Hungary and the EU11 in 2024, and the EU27, from the ticks at or beyond the
  # ratios shown, where the axis ends
  eu11 <- ticks(0.505, 1.835)
  expect_equal(eu11$values, c(0.5, 0.67, 0.8, 1, 1.25, 1.5, 2))
  expect_equal(c(eu11$min, eu11$max), c(0.5, 2))
  eu27 <- ticks(0.463, 2.086)
  expect_equal(eu27$values, c(0.4, 0.5, 0.67, 0.8, 1, 1.25, 1.5, 2, 2.5))
  expect_equal(c(eu27$min, eu27$max), c(0.4, 2.5))
  # Nearly symmetric around 1 on the log scale, and about as far apart
  positions <- log2(eu27$values)
  expect_lt(max(abs(positions + rev(positions))), 0.01)
  expect_lt(max(diff(positions)) / min(diff(positions)), 1.7)
  # Fewer of them where they're fewer than these: the powers of 2, then none (ECharts'
  # own), and the count can be lowered
  expect_equal(ticks(0.41, 23.9)$values, 2^(-2:5))
  expect_null(ticks(0.001, 1000))
  expect_equal(ticks(0.463, 2.086, 8)$values, 2^(-2:2))
  # Always reaching 1, and beyond it, if all the ratios are 1
  expect_equal(ticks(1.3, 2.7)$values, c(1, 1.25, 1.5, 2, 2.5, 3))
  expect_equal(ticks(0.3, 0.9)$values, c(0.25, 0.33, 0.4, 0.5, 0.67, 0.8, 1))
  expect_equal(ticks(1, 1)$values, c(0.8, 1, 1.25))
  # A ratio on a tick is an end of the axis
  expect_equal(ticks(0.5, 2)$values, eu11$values)
})

test_that("markOne() marks off 1 with the line of the series 'one', in place of the x axis line", {
  skip_if_not_installed("V8")
  # What markOne() makes of the options `option` (JavaScript), with `one`, and the
  # style of the line of the x axis: whether the line of the x axis is shown, whether
  # its ticks are set, the years and the name of the axes it keeps, the ends of the y
  # axis for values from 1.5 to 2 (the min) and from 0.2 to 0.5 (the max), the ids of
  # the series, and where the line of the last one marks off, and in which colour
  marked <- \(option, one) js(paste0(
    "(function(o) {
       function end(f, min, max) {
         return typeof f === 'function' ? f({ min: min, max: max }) : f;
       }
       var last = o.series[o.series.length - 1].markLine;
       return { line: o.xAxis.axisLine.show, ticks: 'axisTick' in o.xAxis,
                years: o.xAxis.data, name: o.yAxis.name,
                min: end(o.yAxis.min, 1.5, 2), max: end(o.yAxis.max, 0.2, 0.5),
                series: o.series.map(function(s) { return s.id || ''; }),
                marked: last.data.map(function(m) { return m.yAxis; }),
                color: last.lineStyle.color };
     })(kiadas.markOne(", option, ", %s, { color: '#54555a', width: 1 }))"), one)
  ratios <- marked("{ xAxis: { data: ['2020'] }, yAxis: { name: 'n', max: null },
                     series: [{ data: [] }] }", TRUE)
  expect_false(ratios$line)
  # The ticks are left to ECharts, which hides them on these axes
  expect_false(ratios$ticks)
  expect_identical(ratios$color, "#54555a")
  expect_identical(ratios$years, "2020")
  expect_identical(ratios$name, "n")
  expect_equal(c(ratios$min, ratios$max), c(1, 1))
  expect_identical(ratios$series, c("", "one"))
  expect_equal(ratios$marked, 1)
  # Otherwise the x axis has its line, and the y axis its own ends, but for those
  # given (as the end of the percentages of a whole), and the line of 1 is taken away
  values <- marked("{ yAxis: { max: 100 } }", FALSE)
  expect_true(values$line)
  expect_false(values$ticks)
  expect_null(values$min)
  expect_equal(values$max, 100)
  expect_identical(values$series, "one")
  expect_length(values$marked, 0)
  expect_null(marked("{}", FALSE)$max)
})

test_that("divergingColoring() colours ratios symmetrically around 1 on the log scale", {
  skip_if_not_installed("V8")
  h <- page()$env
  colors <- h$diverging_colors$colors
  n <- length(colors)
  for (name in names(h$ratio_scales)) {
    scale <- h$ratio_scales[[name]]
    coloring <- js("kiadas.divergingColoring(%s, %s, %s, false)", c(0.9, 1.1), colors,
                   scale_json(scale))
    b <- bounds(coloring)
    expect_identical(nrow(coloring$pieces), n)
    expect_identical(coloring$pieces$color, colors)
    expect_true(contiguous(b), label = name)
    # From 1/max to max, a ratio and its inverse in the pieces as far from the middle,
    # and no change (1) in the middle one
    expect_equal(b$lt[-n], scale$max^(-1 + 2 * (seq_len(n - 1) - 0.5) / (n - 1)))
    expect_equal(b$lt[-n] * rev(b$lt[-n]), rep(1, n - 1))
    expect_identical(piece_of(b, 1), (n + 1L) %/% 2L)
    # The legend's ticks are where their values are coloured
    expect_identical(coloring$ticks$label, vapply(scale$ticks, `[[`, "", "label"))
    for (tick in scale$ticks) {
      value <- scale$max^(2 * tick$position - 1)
      expect_equal(piece_of(b, value), round(tick$position * (n - 1)) + 1,
                   label = paste("the piece of the tick", tick$label, "of", name))
    }
  }
})

test_that("divergingColoring() colours differences on a scale of nice bounds around 0", {
  skip_if_not_installed("V8")
  h <- page()$env
  colors <- h$diverging_colors$colors
  n <- length(colors)
  base <- scale_json(h$ratio_scales$base)
  for (values in list(c(1, -50, 120, 3, -7, 200, 15, 9, 0, 4), c(0.0012, -0.003, 0.0004),
                      c(17, 17, 17), c(0, 0, 0), numeric())) {
    coloring <- js("kiadas.divergingColoring(%s, %s, %s, true)", values, colors, base)
    b <- bounds(coloring)
    expect_true(contiguous(b))
    # The end of the scale: the 90th percentile of the sizes of the values, rounded up
    # to 1, 2 or 5 times a power of 10 (or 1, if they're all 0)
    sizes <- sort(abs(values))
    q <- if (length(sizes)) sizes[floor(0.9 * (length(sizes) - 1)) + 1] else 0
    nice <- if (q > 0) {
      candidates <- c(1, 2, 5, 10) * 10^floor(log10(q))
      min(candidates[candidates >= q * (1 - 1e-12)])
    } else 1
    range <- b$lt[n - 1] / ((n - 2) / (n - 1))
    expect_equal(range, nice, label = paste("the end of the scale of", toString(values)))
    expect_equal(b$lt[-n], -rev(b$lt[-n]))
    expect_equal(coloring$ticks$position, c(0, 0.25, 0.5, 0.75, 1))
    expect_true(startsWith(coloring$ticks$label[1], "\u2264 ") &&
                  startsWith(coloring$ticks$label[5], "\u2265 "))
    for (k in 1:5) {
      value <- range * (coloring$ticks$position[k] * 2 - 1)
      expect_equal(piece_of(b, value), round(coloring$ticks$position[k] * (n - 1)) + 1,
                   label = paste("the piece of tick", k))
    }
  }
})

test_that("sequentialColoring() spans the middle 90% of the values with five nice ticks", {
  skip_if_not_installed("V8")
  colors <- page()$env$sequential_colors$colors
  n <- length(colors)
  nice <- as.vector(outer(c(1, 1.5, 2, 2.5, 3, 4, 5, 6, 8), 10^(-6:9)))
  cases <- list(list(c(3.2, 5.1, 7.7, 8.4, 12.9, 15.5, 21.3, 22.8, 35, 41.2), NULL),
                list(c(60, 72.5, 88, 93.1, 99.9), 100), list(c(0.2, 0.4, 0.45, 0.9), 100),
                list(rep(5, 10), NULL), list(c(-12, -3, 4, 30), NULL), list(numeric(), NULL))
  for (case in cases) {
    values <- case[[1]]
    coloring <- js("kiadas.sequentialColoring(%s, %s, %s)", values, colors, case[[2]])
    b <- bounds(coloring)
    expect_true(contiguous(b))
    expect_equal(coloring$ticks$position, (0:4) / 4)
    # The ticks, at the middles of their pieces: from `start` by `step`
    step <- (b$lt[2] - b$lt[1]) * (n - 1) / 4
    start <- b$lt[1] - 4 * step * 0.5 / (n - 1)
    label <- paste("the ticks of", toString(values))
    expect_true(any(abs(nice / step - 1) < 1e-9), label = paste(label, "have a nice step"))
    expect_equal(start / step, round(start / step), tolerance = 1e-9, label = label)
    v <- if (length(values)) values else 0
    expect_lte(start, quantile(v, 0.05, names = FALSE) + 1e-9)
    expect_gte(start + 4 * step, quantile(v, 0.95, names = FALSE) - 1e-9)
    if (!is.null(case[[2]]) && all(v >= 0 & v <= case[[2]])) {
      expect_lte(start + 4 * step, case[[2]] + 1e-9)
    }
  }
})

test_that("negativeSymbolSize() and highlightLabel() mark what they're for", {
  skip_if_not_installed("V8")
  size <- \(value) js(paste0("kiadas.negativeSymbolSize({prop_neg: %s},",
                             " {dimensionNames: ['yearchr', 'prop_neg'], encode: {y: [1]}})"), value)
  expect_equal(size(-2), 4)
  expect_equal(size(0), 0)
  expect_identical(js("kiadas.highlightLabel('Magyarország')('Magyarország')"),
                   "{highlight|Magyarország}")
  expect_identical(js("kiadas.highlightLabel('Magyarország')('Ausztria')"), "Ausztria")
  expect_identical(js("kiadas.highlightLabel(null)('Ausztria')"), "Ausztria")
})

test_that("wrapLines() breaks the lines too wide at their spaces, as few as fit, keeping the breaks", {
  skip_if_not_installed("V8")
  # Each character 1 wide
  wrap <- \(text, width) js("kiadas.wrapLines(%s, %s, function(s) { return s.length; })",
                            text, width)
  name <- "Magyarország kiadása a GDP arányában\n[az összehasonlítási alap többszörösében]"
  # Lines that fit stay as they are
  expect_identical(wrap(name, 41), strsplit(name, "\n")[[1]])
  # The others are broken, but after as many words as fit (a line as wide as the room
  # fits), and the line breaks given are kept
  expect_identical(wrap(name, 25), c("Magyarország kiadása a", "GDP arányában",
                                     "[az összehasonlítási alap", "többszörösében]"))
  # So the lines make the same text, joined by spaces, as the data files and the
  # description for screen readers give the name
  for (width in c(5, 12, 20, 30, 100)) {
    lines <- wrap(name, width)
    label <- paste("broken for a width of", width)
    expect_identical(paste(lines, collapse = " "), gsub("\n", " ", name), label = label)
    # A word wider than the room on a line of its own
    long <- nchar(lines) > width
    expect_true(all(!grepl(" ", lines[long])), label = label)
  }
  expect_identical(wrap("", 10), "")
  expect_identical(wrap("a összehasonlítási b", 5), c("a", "összehasonlítási", "b"))
})

test_that("contrast() gives the ratio or the difference of the reference's value to another's", {
  skip_if_not_installed("V8")
  contrast <- \(measure, reference, value) {
    js("kiadas.contrast(%s, %s, %s)", measure, reference, value)
  }
  expect_equal(contrast("ratio", 3, 2), 1.5)
  expect_equal(contrast("ratio", 0, 2), 0)
  expect_equal(contrast("difference", 3, 2), 1)
  expect_equal(contrast("difference", 2, 3), -1)
  expect_equal(contrast("difference", 0, -2), 2)
  # Without the error of floating-point arithmetic (see difference())
  expect_identical(contrast("difference", 15.6649, 16), -0.3351)
  # The ratio only to a positive value, and neither with a missing one
  expect_null(contrast("ratio", 3, 0))
  expect_null(contrast("ratio", 3, -1))
  for (measure in c("ratio", "difference")) {
    expect_null(contrast(measure, NULL, 2))
    expect_null(contrast(measure, 3, NULL))
  }
})

test_that("groupName() names a group of countries with how many of its members have a value", {
  skip_if_not_installed("V8")
  name <- \(args) js(paste0("kiadas.groupName(", args, ")"))
  # EU3 has four members, of which the fourth has no data at all (no position)
  groups <- "{EU3: {positions: [0, 2, 3], size: 4}}"
  values <- "[1, null, 2, null, 5]"
  expect_identical(name(paste0("'Ausztria', ", groups, ", ", values)), "Ausztria")
  expect_identical(name(paste0("'EU3', undefined, ", values)), "EU3")
  expect_identical(name(paste0("'EU3', ", groups, ", ", values)), "EU3 (2/4 ország)")
  expect_identical(name(paste0("'EU3', ", groups, ", null")), "EU3 (0/4 ország)")
  # Compared with a year with as many members with a value, or with another number of
  # them (none, if the year has no values)
  expect_identical(name(paste0("'EU3', ", groups, ", ", values, ", [3, 3, 3, null], 'a bázisévben'")),
                   "EU3 (2/4 ország)")
  expect_identical(name(paste0("'EU3', ", groups, ", ", values,
                               ", [3, null, null, null], 'a bázisévben'")),
                   "EU3 (2/4 ország, a bázisévben 1)")
  expect_identical(name(paste0("'EU3', ", groups, ", ", values, ", null, 'az előző évben'")),
                   "EU3 (2/4 ország, az előző évben 0)")
})

test_that("lineTooltip() names the title and the points by `rename`, as modeTooltip() keeps it", {
  skip_if_not_installed("V8")
  # With a stand-in for the format of the numbers, as V8 may lack Intl
  tooltips <- js(paste(
    "(function() {",
    "  var numberFormat = kiadas.numberFormat;",
    "  kiadas.numberFormat = function() { return { format: String }; };",
    "  try {",
    "    var format = kiadas.lineTooltip({digits: 1, unit: '', value: 'value.1'},",
    "                                    function(name) { return name + '!'; });",
    "    var points = [{marker: '', name: 'X', seriesName: 'A', value: ['X', 1]},",
    "                  {marker: '', name: 'X', seriesName: 'B', value: ['X', null]}];",
    "    var mode = kiadas.modeTooltip(format, function() { return {digits: 2, unit: ''}; });",
    "    return [format(points), mode(points)];",
    "  } finally {",
    "    kiadas.numberFormat = numberFormat;",
    "  }",
    "})()"
  ))
  expect_length(tooltips, 2)
  for (tooltip in tooltips) {
    expect_match(tooltip, "^X!<br> A!: ")
    # A point without a value is left out
    expect_no_match(tooltip, "B")
  }
})

test_that("difference() is the difference of the decimals, without the error of floating point", {
  skip_if_not_installed("V8")
  difference <- \(a, b) js("kiadas.difference(%s, %s)", a, b)
  # Which a - b has where the two are close
  expect_false(identical(16 - 15.6649, 0.3351))
  expect_identical(difference(16, 15.6649), 0.3351)
  expect_identical(difference(15.6649, 16), -0.3351)
  # However close they are, or however large or small, and also where they're alike
  expect_identical(difference(16.0001, 16), 1e-4)
  expect_identical(difference(31234.5678, 31234.5677), 1e-4)
  expect_identical(difference(0.00123456, 0.00123455), 1e-8)
  expect_identical(difference(-2.5, 1.25), -3.75)
  expect_identical(difference(0, 1.23456e-6), -1.23456e-6)
  # (V8 gives whole numbers as integers)
  expect_identical(as.numeric(difference(7.3, 7.3)), 0)
  expect_identical(as.numeric(difference(0, 0)), 0)
  # Values as the data have them, in pairs close to each other: of 6 significant
  # digits (the countries' values and the percentages), from 1e-4 to 1e5, and of 4
  # decimals (the amounts in Mrd Ft). The difference is that of their decimals, as the
  # nearest double to it: the difference of the integers they are in the unit of their
  # last decimal (`k` decimals), divided by that
  set.seed(5831)
  a6 <- signif(runif(360, 1, 10) * rep(10^(-4:4), length.out = 360), 6)
  b6 <- signif(a6 * (1 + rnorm(360, 0, 0.05)), 6)
  k6 <- pmax(5 - floor(log10(a6)), 5 - floor(log10(b6)), 0)
  a4 <- round(runif(60, 1, 40000), 4)
  b4 <- round(a4 + rnorm(60, 0, 50), 4)
  a <- c(a6, a4)
  b <- c(b6, b4)
  k <- c(k6, rep(4, 60))
  exact <- (round(a * 10^k) - round(b * 10^k)) / 10^k
  expect_identical(js("%s.map(function(p) { return kiadas.difference(p[0], p[1]); })",
                      cbind(a, b)), exact)
  # Which a - b mostly isn't
  expect_gt(sum(a - b != exact), 300)
  # And the differences of such differences, of values of the same size (as of the
  # contrasts of a country in two years, which the contrast charts compare), which the
  # data files then write with as many digits as they have, and no more
  i <- 1:180
  twice <- js(paste0("%s.map(function(p) {",
                     "  return kiadas.difference(kiadas.difference(p[0], p[1]),",
                     "                           kiadas.difference(p[2], p[3]));",
                     "})"), cbind(a6[i], b6[i], a6[i + 180], b6[i + 180]))
  k2 <- pmax(k6[i], k6[i + 180])
  expect_identical(twice, (round(exact[i] * 10^k2) - round(exact[i + 180] * 10^k2)) / 10^k2)
  expect_identical(as.numeric(sprintf("%.15g", twice)), as.numeric(sprintf("%.12g", twice)))
})

test_that("viewData() takes the data of the measure shown, then those of the comparison", {
  skip_if_not_installed("V8")
  data <- jsonlite::toJSON(list(
    unit = "%", digits = 1, modes = list(relative = list(unit = "r")),
    contrasts = list(ratio = list(unit = "", digits = 2,
                                  modes = list(relative = list(unit = "rr"))),
                     difference = list(unit = "pp"))
  ), auto_unbox = TRUE)
  # Of the view `view`, a JavaScript object
  view_data <- \(view) js_context()$get(sprintf("kiadas.viewData(%s, %s)", data, view))
  expect_identical(view_data("{display: null}")$unit, "%")
  expect_identical(view_data("{display: 'relative'}")$unit, "r")
  expect_identical(view_data("{display: 'previous'}")$unit, "%")
  expect_identical(view_data("{display: null, contrast: 'ratio'}")$unit, "")
  expect_identical(view_data("{display: 'relative', contrast: 'ratio'}")$unit, "rr")
  # A measure without comparisons of its own takes the others
  expect_identical(view_data("{display: 'relative', contrast: 'difference'}")$unit, "r")
  expect_identical(view_data("{display: null, contrast: 'difference'}")$unit, "pp")
  # What doesn't differ stays as it is
  expect_identical(view_data("{display: 'relative', contrast: 'ratio'}")$digits, 2L)
  expect_identical(view_data("{display: 'relative'}")$digits, 1L)
})

test_that("comparison() compares by the method that `methodOf` gives, else by its buttons", {
  skip_if_not_installed("V8")
  # What the comparison shows (see display()), and the value it compares: of 2019
  # with the base year, 2020, or of 2020 with the previous year, 2019, of the values
  # 0.8 (2019) and 0.64 (2020), with the radio buttons that switch between the values
  # and comparing them at `display`, by the method that `method` gives as `methodOf`,
  # if any, else by the radio buttons of the method at `buttons`, if any. With
  # stand-ins for the controls, which comparison() finds by their ids
  compared <- \(display, method = NULL, buttons = NULL) js(
    "(function(display, method, buttons) {
       function radios(value) {
         return { parentElement: {}, addEventListener: function() {},
                  querySelector: function() { return { value: value }; } };
       }
       var elements = {
         base: { id: 'base', value: 1, max: 1, dataset: {}, parentElement: {},
                 setAttribute: function() {}, addEventListener: function() {} },
         mode: radios(display), method: buttons && radios(buttons)
       };
       document.getElementById = function(id) { return elements[id] || null; };
       try {
         var c = kiadas.comparison(
           null, { baseId: 'base', modeId: 'mode', methodId: buttons && 'method', year: '2020' },
           ['2019', '2020'], function() {}, method && function() { return method; }
         );
         var values = { '2019': 0.8, '2020': 0.64 }, compare = c.comparer();
         var y = display === 'previous' ? '2020' : '2019';
         return { display: c.display(),
                  value: compare && compare(y, values[y], function(y) { return values[y]; }) };
       } finally {
         delete document.getElementById;
       }
     })(%s, %s, %s)", display, method, buttons)
  # The differences exactly those of the decimals (see difference()), which 0.8 - 0.64
  # isn't in floating-point arithmetic
  expect_identical(compared("relative", "difference")$display, "relativeDifference")
  expect_identical(compared("relative", "difference")$value, 0.16)
  expect_identical(compared("relative", "ratio")$display, "relative")
  expect_equal(compared("relative", "ratio")$value, 0.8 / 0.64)
  expect_identical(compared("previous", "difference")$display, "previousDifference")
  expect_identical(compared("previous", "difference")$value, -0.16)
  expect_identical(compared("previous", "ratio")$display, "previous")
  expect_equal(compared("previous", "ratio")$value, 0.64 / 0.8)
  # Shown as they are, nothing is compared, whatever the method
  expect_null(compared("value", "difference")$display)
  expect_null(compared("value", "difference")$value)
  # Without `methodOf`, by the radio buttons of the method, or else by the ratios
  expect_identical(compared("relative", buttons = "difference")$display, "relativeDifference")
  expect_identical(compared("relative", buttons = "difference")$value, 0.16)
  expect_identical(compared("relative")$display, "relative")
  expect_equal(compared("relative")$value, 0.8 / 0.64)
})

# The columns of a waterfall chart (see kiadas.waterfallColumns()) of the main groups
# `rows`, each a list of its `name` and the `values` of the two countries, the first
# one's first (NA for none), by the measure `measure`, as bars or as a waterfall: a
# list of their names, contrasts, starts and ends, whether each is the total, and the
# values of the two countries (`from` and `to`), in the order of the columns, or NULL
waterfall_columns <- function(rows, measure, bars) {
  json <- jsonlite::toJSON(rows, auto_unbox = TRUE, digits = NA, na = "null")
  js(paste0(
    "(function(columns) {
       function field(f) { return columns.map(f); }
       return columns && {
         name: field(function(c) { return c.name; }),
         contrast: field(function(c) { return c.contrast; }),
         start: field(function(c) { return c.start; }),
         end: field(function(c) { return c.end; }),
         total: field(function(c) { return !!c.total; }),
         from: field(function(c) { return c.values[0]; }),
         to: field(function(c) { return c.values[1]; })
       };
     })(kiadas.waterfallColumns(", json, ", %s, %s))"), measure, bars)
}

test_that("waterfallColumns() sorts the differences or the ratios, and starts them from 0 or 1", {
  skip_if_not_installed("V8")
  # Two of the same difference and ratio (d and e, in that order), and two whose
  # difference has an error of floating-point arithmetic (c and f, as 16 - 15.6649
  # isn't 0.3351)
  rows <- list(list(name = "a", values = c(2, 3)), list(name = "b", values = c(4, 1)),
               list(name = "c", values = c(1.1, 1.2)), list(name = "d", values = c(3, 3)),
               list(name = "e", values = c(2.5, 2.5)), list(name = "f", values = c(16, 15.6649)))
  from <- vapply(rows, \(r) r$values[1], 0)
  to <- vapply(rows, \(r) r$values[2], 0)
  # The wholes, the sums to 5 significant digits
  wholes <- signif(c(sum(from), sum(to)), 5)
  # In decreasing order, the equal ones in their order, then the total, with the
  # values of each country (the total's are the wholes)
  differences <- waterfall_columns(rows, "difference", TRUE)
  expect_identical(differences$name, c("a", "c", "d", "e", "f", "b", "Összesen"))
  expect_identical(differences$total, c(rep(FALSE, 6), TRUE))
  order <- match(differences$name[1:6], vapply(rows, `[[`, "", "name"))
  expect_equal(differences$from, c(from[order], wholes[1]), tolerance = 1e-14)
  expect_equal(differences$to, c(to[order], wholes[2]), tolerance = 1e-14)
  # Exactly the differences of the decimals, as the data files then have them
  expect_identical(differences$contrast, c(1, 0.1, 0, 0, -0.3351, -3, -2.235))
  # As bars, each from 0 (V8 gives whole numbers as integers)
  expect_identical(as.numeric(differences$start), rep(0, 7))
  expect_identical(differences$end, differences$contrast)
  # In a waterfall, each step from where the one before ended, the last one ending at
  # the difference of the wholes, from which the total starts at 0
  waterfall <- waterfall_columns(rows, "difference", FALSE)
  expect_identical(waterfall$name, differences$name)
  steps <- cumsum(differences$contrast[1:6])
  expect_equal(waterfall$start, c(0, steps[1:5], 0))
  expect_equal(waterfall$end, c(steps[1:5], -2.235, -2.235))
  # The ratios from 1, in decreasing order, the total that of the wholes; to 12
  # significant digits, the same as bars or not
  ratios <- waterfall_columns(rows, "ratio", TRUE)
  expect_identical(ratios, waterfall_columns(rows, "ratio", FALSE))
  expect_identical(ratios$name, c("a", "c", "d", "e", "f", "b", "Összesen"))
  expected <- c(to[order] / from[order], wholes[2] / wholes[1])
  expect_equal(ratios$contrast, expected, tolerance = 1e-11)
  expect_identical(ratios$contrast, as.numeric(sprintf("%.12g", ratios$contrast)))
  expect_identical(as.numeric(ratios$start), rep(1, 7))
  expect_identical(ratios$end, ratios$contrast)
})

test_that("waterfallColumns() makes no columns without every value, or for ratios, positive ones", {
  skip_if_not_installed("V8")
  rows <- \(value) list(list(name = "a", values = c(2, 3)), list(name = "b", values = c(value, 1)))
  for (measure in c("difference", "ratio")) {
    expect_null(waterfall_columns(rows(NA), measure, TRUE), label = measure)
  }
  # The ratios of a value that isn't positive, or to one, aren't on a log axis
  expect_null(waterfall_columns(rows(0), "ratio", TRUE))
  expect_null(waterfall_columns(rows(-0.5), "ratio", TRUE))
  expect_null(waterfall_columns(list(list(name = "a", values = c(2, -1))), "ratio", TRUE))
  expect_identical(waterfall_columns(rows(-0.5), "difference", TRUE)$contrast, c(1.5, 1, 2.5))
  # Shares of the whole spending add up to 100 for both countries, to 5 significant
  # digits, however their decimals do, so the two differ by 0, and their ratio is 1
  shares <- list(list(name = "a", values = c(60.1234, 49.9999)),
                 list(name = "b", values = c(39.8765, 50.0002)))
  last <- \(columns) columns$contrast[length(columns$contrast)]
  expect_identical(last(waterfall_columns(shares, "difference", FALSE)), 0)
  expect_identical(last(waterfall_columns(shares, "ratio", TRUE)), 1)
})

test_that("pairPositions() places two sliders at their years or the nearest, but keeps them apart", {
  skip_if_not_installed("V8")
  # The positions (from 0) among `offered` of `years`, the year compared with first
  positions <- \(offered, years) {
    js("kiadas.pairPositions(%s, %s)", I(as.character(offered)), I(as.character(years)))
  }
  cash <- 2001:2025
  # Their own years, if they're offered, in either order, or the same one
  expect_identical(positions(cash, c(2010, 2015)), c(9L, 14L))
  expect_identical(positions(cash, c(2015, 2010)), c(14L, 9L))
  expect_identical(positions(cash, c(2020, 2020)), c(19L, 19L))
  # Else the nearest ones, the earlier of two as near (as kiadas.offerYears() does)
  expect_identical(positions(c(2001, 2003:2027), c(2002, 2010)), c(0L, 8L))
  expect_identical(js("kiadas.nearestYear(%s, '2002')", I(c("2001", "2003"))), 0L)
  # But the last two years of the plan, beyond the years of the actual spending, are the
  # last two of those, not the last one twice; and the order stays, the year compared
  # with moving away from the year examined, or the other way round at the end
  expect_identical(positions(cash, c(2026, 2027)), c(23L, 24L))
  expect_identical(positions(cash, c(2027, 2025)), c(24L, 23L))
  expect_identical(positions(c(2001, 2003:2027), c(2002, 2001)), c(1L, 0L))
  # Unless there's only one year to offer
  expect_identical(positions(2001, c(2026, 2027)), c(0L, 0L))
})

test_that("waterfallFilters() hides the display while the ratios are chosen, keeping the one chosen", {
  skip_if_not_installed("V8")
  # Whether the buttons of the display are hidden, and which of them is checked (and
  # disabled, as none should be), at first and after each of `steps`, with stand-ins for
  # the radio buttons of the measure, at first at `contrast`, and of the display (in a
  # div of their own), at first at `display`, which waterfallFilters() finds by their
  # ids: each step the group ('contrast' or 'display') and the value whose button the
  # reader checks, which raises the group's change event
  states <- \(contrast, display, steps) js(
    "(function(contrast, display, steps) {
       function group(values, checked) {
         var listeners = [];
         var inputs = values.map(function(value) {
           return { value: value, checked: value === checked, disabled: false };
         });
         return {
           inputs: inputs, parentElement: { hidden: false },
           querySelector: function() {
             return inputs.find(function(input) { return input.checked; }) || null;
           },
           querySelectorAll: function() { return inputs; },
           addEventListener: function(type, f) { listeners.push(f); },
           check: function(value) {
             inputs.forEach(function(input) { input.checked = input.value === value; });
             listeners.forEach(function(f) { f(); });
           }
         };
       }
       var groups = { contrast: group(['ratio', 'difference'], contrast),
                      display: group(['bars', 'waterfall'], display) };
       function state() {
         return (groups.display.parentElement.hidden ? 'hidden: ' : '') +
           groups.display.inputs.map(function(input) {
             return (input.disabled ? '(' + input.value + ')' : input.value) +
               (input.checked ? '*' : '');
           }).join(' ');
       }
       document.getElementById = function(id) { return groups[id] || null; };
       try {
         kiadas.waterfallFilters({ contrastId: 'contrast', displayId: 'display' });
         var states = [state()];
         steps.forEach(function(step) {
           groups[step[0]].check(step[1]);
           states.push(state());
         });
         return states;
       } finally {
         delete document.getElementById;
       }
     })(%s, %s, %s)", contrast, display, I(steps))
  # The waterfall chosen is checked again when the differences are chosen again, and
  # so are the bars, once chosen instead
  expect_identical(
    states("difference", "waterfall",
           list(c("contrast", "ratio"), c("contrast", "difference"), c("display", "bars"),
                c("contrast", "ratio"), c("contrast", "difference"))),
    c("bars waterfall*", "hidden: bars* waterfall", "bars waterfall*", "bars* waterfall",
      "hidden: bars* waterfall", "bars* waterfall")
  )
  # At once, as the page is read (as the browser may have restored the ratios)
  expect_identical(states("ratio", "waterfall", list(c("contrast", "difference"))),
                   c("hidden: bars* waterfall", "bars waterfall*"))
})

test_that("countryFilters() offers neither the share of the total nor of a main group for the total", {
  skip_if_not_installed("V8")
  # The radio buttons of the columns at first and after each of `steps`, as in the test
  # of waterfallFilters() above (the hidden ones in parentheses), with stand-ins for the
  # main group dropdown, at first at `main`, which offers the total, the subgroup
  # dropdown, which countryFilters() fills in, and the radio buttons, at first at
  # `checked`: each step the control ('main', 'sub' or 'choice') and the value the reader
  # chooses with it, which raises its change event
  states <- \(main, checked, steps) js(
    "(function(main, checked, steps) {
       function listening(el) {
         var listeners = [];
         el.addEventListener = function(type, f) { listeners.push(f); };
         el.dispatchEvent = function() { listeners.forEach(function(f) { f(); }); };
         return el;
       }
       var current = checked;
       var inputs = ['propgdp', 'prop', 'propParent'].map(function(value) {
         var input = { value: value, hidden: false, labels: [{ hidden: false }] };
         // Checking one unchecks the others, as in a group of radio buttons
         Object.defineProperty(input, 'checked', {
           get: function() { return current === value; },
           set: function(on) { if (on) current = value; }
         });
         return input;
       });
       var els = {
         main: listening({ value: main }),
         sub: listening({ value: '', replaceChildren: function() {
           this.value = arguments[0].value;
         } }),
         choice: listening({
           parentElement: { hidden: false },
           querySelector: function() {
             return inputs.find(function(input) { return input.checked; }) || null;
           },
           querySelectorAll: function() { return inputs; }
         })
       };
       function state() {
         return (els.choice.parentElement.hidden ? 'hidden: ' : '') +
           inputs.map(function(input) {
             return (input.hidden ? '(' + input.value + ')' : input.value) +
               (input.checked ? '*' : '');
           }).join(' ');
       }
       kiadas.provide('test_subgroups', {
         'Mindösszesen': ['Összes'], 'A': ['Összes', 'A1'], 'B': ['Összes']
       });
       document.getElementById = function(id) { return els[id] || null; };
       window.Option = function(text, value) { this.text = text; this.value = value; };
       window.Event = function(type) { this.type = type; };
       try {
         kiadas.countryFilters({
           subgroups: 'test_subgroups', parentColumns: ['propParent'], mainId: 'main',
           hasSub: true, subId: 'sub', choiceId: 'choice', total: 'Mindösszesen',
           totalColumns: ['prop']
         });
         var states = [state()];
         steps.forEach(function(step) {
           if (step[0] === 'choice') {
             inputs.find(function(input) { return input.value === step[1]; }).checked = true;
           } else {
             els[step[0]].value = step[1];
           }
           els[step[0]].dispatchEvent();
           states.push(state());
         });
         return states;
       } finally {
         delete document.getElementById;
         delete window.Option;
         delete window.Event;
       }
     })(%s, %s, %s)", main, checked, I(steps))
  # For the total, only the share of the GDP is offered, but the buttons are still shown,
  # so that they tell what the chart shows; and the column chosen is checked again once
  # a category is chosen that it's offered for
  expect_identical(
    states("A", "prop",
           list(c("main", "Mindösszesen"), c("main", "A"), c("sub", "A1"),
                c("choice", "propParent"), c("main", "Mindösszesen"), c("main", "B"))),
    c("propgdp prop* (propParent)", "propgdp* (prop) (propParent)",
      "propgdp prop* (propParent)", "propgdp prop* propParent", "propgdp prop propParent*",
      "propgdp* (prop) (propParent)", "propgdp* prop (propParent)")
  )
  # At once, as the page is read (as the browser may have restored the total)
  expect_identical(states("Mindösszesen", "prop", list(c("main", "A"))),
                   c("propgdp* (prop) (propParent)", "propgdp prop* (propParent)"))
})

# The data files of the download menu (kiadas.downloadFiles in js/download.js)

# A table as the download menu gives it (see table() in kiadas.downloadMenu()): the
# header, then a row for each year, with its value in each column, or NA (undefined in
# JavaScript) where it has none. With text that a CSV file has to quote (with ";", '"'
# or a line break) and XML has to escape ("&", "<", ">"), and numbers with a decimal
# point, with more than 15 significant digits, or so small that they're written with
# an exponent. And the caption before it, the name of the y axis
download_rows <- list(
  list("Év", "Kiadás [%]", "Megjegyzés"),
  list(2024, 1.5, "Egészségügy"),
  list(2025, -0.25, "a; b"),
  list(2026, 0.1 + 0.2, "a \"b\""),
  list(2027, 1 / 3, "két\nsor"),
  list(2028, NA, NA),
  list(2029, 123456.7, "a & <b>"),
  list(2030, 1.2e-7, "a, b")
)
download_caption <- "Kiadás a GDP %-ában [eltérés a bázisévtől, százalékpont]"

# The values of the `j`-th column of download_rows, without its header
download_column <- function(j) unlist(lapply(download_rows[-1], `[[`, j))

# The numbers `x` to 15 significant digits, as the data files write them (as R does)
digits_15 <- function(x) {
  vapply(x, \(v) if (is.na(v)) NA_real_ else as.numeric(sprintf("%.15g", v)), 0)
}

# What the zip archives of kiadas.downloadFiles have before each of their files, as
# they're all XML documents
xml_declaration <- '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>\n'

# `x` as JSON for the call() of V8, with the numbers to 17 significant digits, so that
# JavaScript gets exactly the same ones, and NA as null
as_json <- function(x) {
  V8::JS(jsonlite::toJSON(x, auto_unbox = TRUE, digits = I(17), na = "null"))
}

# The file (a Blob, see js_context()) that the JavaScript function `fun` makes of the
# arguments `...` (as the call() of V8 passes them: as JSON, unless they're JS()): its
# bytes, with its MIME type as their attribute "type"
js_file <- function(fun, ...) {
  file <- js_context()$call(sprintf(
    "function() {
       var blob = (%s).apply(null, arguments);
       return { type: blob.type, bytes: blob.bytes };
     }", fun), ...)
  structure(as.raw(file$bytes), type = file$type)
}

# The data file that the download menu saves in the format `format` ("csv" or "xlsx")
# of the rows `rows` (as download_rows), after the caption `caption` (none if NULL),
# as js_file() gives it
download_file <- function(format, rows, caption = NULL) {
  js_file(sprintf(
    "function(rows, caption) {
       return kiadas.downloadFiles.%s(rows.map(function(row) {
         return row.map(function(cell) { return cell === null ? undefined : cell; });
       }), caption === null ? undefined : caption);
     }", format), as_json(rows), if (is.null(caption)) V8::JS("null") else caption)
}

# The bytes `bytes` as text, in UTF-8
utf8_text <- function(bytes) {
  text <- rawToChar(as.vector(bytes))
  Encoding(text) <- "UTF-8"
  text
}

# The files of the zip archive `bytes` (see js_file()), as utils::unzip() lists and
# extracts them: their contents as text, by name, in the order of the archive
unzipped <- function(bytes) {
  dir <- withr::local_tempdir()
  archive <- file.path(dir, "archive.zip")
  writeBin(as.vector(bytes), archive)
  names <- utils::unzip(archive, list = TRUE)$Name
  utils::unzip(archive, exdir = file.path(dir, "files"))
  setNames(lapply(file.path(dir, "files", names), \(path) {
    utf8_text(readBin(path, "raw", file.size(path)))
  }), names)
}

# The entries of the zip archive `bytes` (see js_file()) as its central directory
# lists them, read here independently of utils::unzip(): for each, its name in the
# central directory and in its local header (`name` and `local_name`), the fields
# that both headers have (`central` and `local`: the version needed to extract it, the
# flags, the method of compression, the time, the date, the CRC-32, and the compressed
# and the uncompressed size), and the data after its local header (`data`). Stops
# unless each record has its signature where the others say it is
zip_entries <- function(bytes) {
  bytes <- as.vector(bytes)
  # The little-endian unsigned integer of `size` bytes from `at` (from 1)
  int <- \(at, size) sum(as.numeric(bytes[at + seq_len(size) - 1]) * 256^(seq_len(size) - 1))
  sizes <- c(2, 2, 2, 2, 2, 4, 4, 4)
  fields <- \(at) mapply(int, at + cumsum(c(0, head(sizes, -1))), sizes)
  # The end of the central directory: the last 22 bytes, as the archive has no comment
  end <- length(bytes) - 21
  stopifnot(int(end, 4) == 0x06054b50, int(end + 20, 2) == 0)
  at <- int(end + 16, 4) + 1
  entries <- list()
  for (k in seq_len(int(end + 10, 2))) {
    stopifnot(int(at, 4) == 0x02014b50)
    local_at <- int(at + 42, 4) + 1
    stopifnot(int(local_at, 4) == 0x04034b50)
    data_at <- local_at + 30 + int(local_at + 26, 2) + int(local_at + 28, 2)
    entries[[k]] <- list(
      name = rawToChar(bytes[at + 46 + seq_len(int(at + 28, 2)) - 1]),
      local_name = rawToChar(bytes[local_at + 30 + seq_len(int(local_at + 26, 2)) - 1]),
      central = fields(at + 6), local = fields(local_at + 4),
      data = bytes[data_at + seq_len(int(local_at + 18, 4)) - 1]
    )
    at <- at + 46 + int(at + 28, 2) + int(at + 30, 2) + int(at + 32, 2)
  }
  # The central directory ends where its end begins, as long as its end says
  stopifnot(at == end, at - int(end + 16, 4) - 1 == int(end + 12, 4))
  entries
}

# The sheet of the Excel file `bytes` (see download_file()), parsed, without its
# namespace
xlsx_sheet <- function(bytes) {
  sheet <- xml2::read_xml(unzipped(bytes)[["xl/worksheets/sheet1.xml"]])
  xml2::xml_ns_strip(sheet)
  sheet
}

# The cells of the sheet `sheet` (see xlsx_sheet()): a row for each, with its
# reference (as "B3"), its type ("n" for a number, as for a cell without one,
# "inlineStr" for text) and its value as text (with XML's entities decoded)
sheet_cells <- function(sheet) {
  cells <- xml2::xml_find_all(sheet, "//c")
  data.table(ref = xml2::xml_attr(cells, "r"),
             type = xml2::xml_attr(cells, "t", default = "n"),
             value = xml2::xml_text(cells))
}

# The names of the columns `j` of a sheet (from 1): A to Z, then AA, AB...
excel_column <- function(j) vapply(j, \(k) {
  name <- ""
  while (k > 0) {
    name <- paste0(LETTERS[(k - 1) %% 26 + 1], name)
    k <- (k - 1) %/% 26
  }
  name
}, "")

# The cells that a sheet of the rows `rows` (as download_rows) should have, as
# sheet_cells() gives them: the text as it is, the numbers to 15 significant digits
# (as R writes them), and none where a row has no value
expected_cells <- function(rows) {
  rbindlist(lapply(seq_along(rows), \(i) rbindlist(lapply(seq_along(rows[[i]]), \(j) {
    cell <- rows[[i]][[j]]
    if (is.na(cell)) return(NULL)
    text <- is.character(cell)
    data.table(ref = paste0(excel_column(j), i), type = if (text) "inlineStr" else "n",
               value = if (text) cell else sprintf("%.15g", cell))
  }))))
}

test_that("the CSV file has the cells as Excel reads them with Hungarian settings", {
  skip_if_not_installed("V8")
  # And a line break as Windows writes it
  rows <- c(download_rows, list(list(2031, NA, "egy\r\nkettő")))
  csv <- download_file("csv", rows, download_caption)
  expect_identical(attr(csv, "type"), "text/csv;charset=utf-8")
  # In UTF-8, as its byte order mark tells Excel: a line for the caption and for each
  # row, each ended by CRLF, of its cells separated by semicolons, the numbers with
  # decimal commas and 15 significant digits at most, the text quoted where it has a
  # semicolon, a quote or a line break (with its quotes doubled), and nothing where the
  # row has no value
  expect_identical(csv[1:3], as.raw(c(0xef, 0xbb, 0xbf)))
  expect_identical(utf8_text(csv[-(1:3)]), paste0(c(
    download_caption,
    "Év;Kiadás [%];Megjegyzés",
    "2024;1,5;Egészségügy",
    "2025;-0,25;\"a; b\"",
    "2026;0,3;\"a \"\"b\"\"\"",
    "2027;0,333333333333333;\"két\nsor\"",
    "2028;;",
    "2029;123456,7;a & <b>",
    "2030;1,2e-7;a, b",
    "2031;;\"egy\r\nkettő\""
  ), "\r\n", collapse = ""))
})

test_that("a CSV reader with Hungarian settings reads back the cells of the CSV file", {
  skip_if_not_installed("V8")
  text <- utf8_text(download_file("csv", download_rows, download_caption)[-(1:3)])
  # Without the caption, the line before the header
  got <- utils::read.csv2(text = text, skip = 1, colClasses = "character",
                          na.strings = character(), check.names = FALSE)
  expect_identical(names(got), unlist(download_rows[[1]]))
  # The numbers with decimal commas, to 15 significant digits, and nothing for no value
  number <- \(x) as.numeric(chartr(",", ".", x))
  expect_identical(number(got[[1]]), download_column(1))
  expect_identical(number(got[[2]]), digits_15(download_column(2)))
  expect_identical(got[[3]], ifelse(is.na(download_column(3)), "", download_column(3)))
})

test_that("the Excel file is a workbook with a sheet, as the parts of its format say", {
  skip_if_not_installed("V8")
  xlsx <- download_file("xlsx", download_rows, download_caption)
  type <- "application/vnd.openxmlformats-"
  expect_identical(attr(xlsx, "type"), paste0(type, "officedocument.spreadsheetml.sheet"))
  parts <- unzipped(xlsx)
  expect_named(parts, c("[Content_Types].xml", "_rels/.rels", "xl/workbook.xml",
                        "xl/_rels/workbook.xml.rels", "xl/worksheets/sheet1.xml"))
  expect_true(all(startsWith(unlist(parts), xml_declaration)))
  docs <- lapply(parts, xml2::read_xml)
  # Each in the namespace of its kind of part (see ECMA-376), as Excel requires
  ns <- "http://schemas.openxmlformats.org/"
  expect_identical(vapply(docs, \(doc) xml2::xml_ns(doc)[["d1"]], "", USE.NAMES = FALSE),
                   paste0(ns, c("package/2006/content-types", "package/2006/relationships",
                                "spreadsheetml/2006/main", "package/2006/relationships",
                                "spreadsheetml/2006/main")))
  invisible(lapply(docs, xml2::xml_ns_strip))
  # The attribute `value` of the elements `xpath` of the part `part`, by their
  # attribute `key`
  attrs <- \(part, xpath, key, value) {
    nodes <- xml2::xml_find_all(docs[[part]], xpath)
    setNames(xml2::xml_attr(nodes, value), xml2::xml_attr(nodes, key))
  }
  # The content types of the parts
  expect_identical(attrs("[Content_Types].xml", "//Default", "Extension", "ContentType"),
                   c(rels = paste0(type, "package.relationships+xml"), xml = "application/xml"))
  expect_identical(
    attrs("[Content_Types].xml", "//Override", "PartName", "ContentType"),
    c("/xl/workbook.xml" = paste0(type, "officedocument.spreadsheetml.sheet.main+xml"),
      "/xl/worksheets/sheet1.xml" = paste0(type, "officedocument.spreadsheetml.worksheet+xml"))
  )
  # The relationships that lead from the package to the workbook, and from the
  # workbook to its sheet, "Adatok"
  relationships <- paste0(ns, "officeDocument/2006/relationships")
  expect_identical(attrs("_rels/.rels", "//Relationship", "Target", "Type"),
                   c("xl/workbook.xml" = paste0(relationships, "/officeDocument")))
  expect_identical(attrs("xl/_rels/workbook.xml.rels", "//Relationship", "Target", "Type"),
                   c("worksheets/sheet1.xml" = paste0(relationships, "/worksheet")))
  expect_identical(attrs("xl/_rels/workbook.xml.rels", "//Relationship", "Id", "Target"),
                   c(rId1 = "worksheets/sheet1.xml"))
  sheet <- xml2::xml_find_first(docs[["xl/workbook.xml"]], "//sheet")
  expect_identical(xml2::xml_attr(sheet, "name"), "Adatok")
  expect_identical(xml2::xml_attr(sheet, "r:id", ns = c(r = relationships)), "rId1")
})

test_that("the Excel file has each cell in its place, the numbers as numbers, the text as text", {
  skip_if_not_installed("V8")
  sheet <- xlsx_sheet(download_file("xlsx", download_rows, download_caption))
  rows <- c(list(list(download_caption)), download_rows)
  # A row for the caption, alone in its first cell (from which it spills over the empty
  # ones next to it), and for each row of the table, numbered from 1
  expect_identical(xml2::xml_attr(xml2::xml_find_all(sheet, "//sheetData/row"), "r"),
                   as.character(seq_along(rows)))
  got <- sheet_cells(sheet)
  expected <- expected_cells(rows)
  expect_identical(got[, .(ref, type)], expected[, .(ref, type)])
  # The text as it is (escaped in the XML), the numbers to 15 significant digits
  expect_identical(got[type == "inlineStr", value], expected[type == "inlineStr", value])
  expect_identical(as.numeric(got[type == "n", value]),
                   as.numeric(expected[type == "n", value]))
})

test_that("the Excel file's columns are as wide as their headers, within limits", {
  skip_if_not_installed("V8")
  # Of a table of the header alone, as of a chart that shows nothing, after a caption
  # longer than them all, which doesn't widen them
  headers <- list("Év", "Kiadás [%]", strrep("Hosszú név ", 6))
  xlsx <- download_file("xlsx", list(headers), strrep("Felirat ", 20))
  cols <- xml2::xml_find_all(xlsx_sheet(xlsx), "//cols/col")
  expect_identical(xml2::xml_attr(cols, "min"), as.character(seq_along(headers)))
  expect_identical(xml2::xml_attr(cols, "max"), as.character(seq_along(headers)))
  # 2 characters wider than the header, but 10 at least and 50 at most
  expect_identical(as.numeric(xml2::xml_attr(cols, "width")), c(10, 12, 50))
  expect_true(all(xml2::xml_attr(cols, "customWidth") == "1"))
})

test_that("the Excel file names the columns after Z as Excel does (AA, AB...)", {
  skip_if_not_installed("V8")
  expect_identical(excel_column(c(1, 26, 27, 52, 53, 702, 703)),
                   c("A", "Z", "AA", "AZ", "BA", "ZZ", "AAA"))
  # As a table of the countries has more than 26 columns, up to the first of 3 letters
  n <- 703
  rows <- list(as.list(paste0("c", seq_len(n))), as.list(as.numeric(seq_len(n))))
  cells <- sheet_cells(xlsx_sheet(download_file("xlsx", rows)))
  expect_identical(cells$ref, paste0(excel_column(seq_len(n)), rep(1:2, each = n)))
})

test_that("a reader of Excel files reads back the cells of the Excel file", {
  skip_if_not_installed("V8")
  skip_if_not_installed("readxl")
  # readxl, not openxlsx, which leaves XML's entities in the text of inline strings
  # (as "&amp;")
  read <- \(bytes, ...) {
    path <- withr::local_tempfile(fileext = ".xlsx")
    writeBin(as.vector(bytes), path)
    as.data.frame(suppressMessages(readxl::read_excel(path, ...)))
  }
  xlsx <- download_file("xlsx", download_rows, download_caption)
  expect_identical(read(xlsx, col_names = FALSE, n_max = 1)[[1]], download_caption)
  got <- read(xlsx, skip = 1)
  expect_identical(names(got), unlist(download_rows[[1]]))
  expect_identical(got[[1]], download_column(1))
  expect_identical(got[[2]], digits_15(download_column(2)))
  expect_identical(got[[3]], download_column(3))
  # And the columns after Z, in their places
  n <- 703
  wide <- read(download_file("xlsx", list(as.list(paste0("c", seq_len(n))),
                                          as.list(as.numeric(seq_len(n))))))
  expect_identical(names(wide), paste0("c", seq_len(n)))
  expect_identical(unlist(wide, use.names = FALSE), as.numeric(seq_len(n)))
})

test_that("the zip archive stores its files as the format says, and zip readers read them", {
  skip_if_not_installed("V8")
  # One of more bytes than characters, as the sizes are of the bytes
  files <- list("a.xml" = "<a>Magyarország – ő</a>", "xl/b.xml" = "<b/>")
  zip <- js_file("kiadas.downloadFiles.zip", as_json(files), "application/zip")
  expect_identical(attr(zip, "type"), "application/zip")
  # Each an XML document, in UTF-8, after its declaration
  contents <- lapply(files, \(f) charToRaw(enc2utf8(paste0(xml_declaration, f))))
  entries <- zip_entries(zip)
  expect_identical(vapply(entries, `[[`, "", "name"), names(files))
  for (entry in entries) {
    label <- paste("the entry of", entry$name)
    expect_identical(entry$local_name, entry$name, label = label)
    # The same fields in both headers: no flags (as the CRC-32 and the sizes are in the
    # headers, not after the data), stored (method 0), so the data are the file as it
    # is, with its CRC-32 and its size
    expect_identical(entry$local, entry$central, label = label)
    expect_identical(entry$central[2:3], c(0, 0), label = label)
    expect_identical(entry$data, contents[[entry$name]], label = label)
    expect_identical(entry$central[7:8], rep(as.numeric(length(entry$data)), 2), label = label)
    crc <- digest::digest(entry$data, algo = "crc32", serialize = FALSE)
    expect_identical(entry$central[6], as.numeric(paste0("0x", crc)), label = label)
  }
  # And as utils::unzip() extracts them
  expect_identical(unzipped(zip), lapply(contents, utf8_text))
})

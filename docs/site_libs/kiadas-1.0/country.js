// The parts of the charts of the countries, of country_chart(),
// country_lines_chart(), country_contrast_chart(), country_heatmap(),
// country_contrast_heatmap(), country_stack_chart() and country_waterfall_chart() in
// charts.R: their bars, lines, cells and columns (countryBars, countryLines,
// countryHeatmap, countryStacks, countryWaterfall). Each is the render hook of the
// function of charts.R that it's named after (add_country_bars() and so on), which
// describes what it does: htmlwidgets calls it with the chart's element `el`, its
// data `x`, and the hook's `data`. countryLines and countryHeatmap share what they
// have in common (countryYears), and countryWaterfall has its columns computed by a
// function of its own (waterfallColumns)

// The render hook of add_country_bars()
kiadas.countryBars = function(el, x, data) {
  var chart = echarts.getInstanceByDom(el);
  var main = document.getElementById(data.mainId);
  var sub = document.getElementById(data.subId);
  var choice = data.columnId && document.getElementById(data.columnId);
  var slider = document.getElementById(data.yearId);
  // The chosen year, the years offered, and whether the bars have been drawn at
  // first (after which a new year means that the controls changed it)
  var year = data.year, offered = [], ready = false;

  // The label of the chosen category
  function category() { return sub.value === 'Összesen' ? main.value : sub.value; }
  function column() { return choice ? kiadas.checked(choice) : data.columns[0]; }
  // The values of the chosen category in the chosen column, by year
  function values() {
    return kiadas.json(data.valuesId)[category()][column()];
  }

  // After hiding the tooltip (see kiadas.hideTip())
  slider.addEventListener('input', function() {
    if (ready) kiadas.hideTip(chart);
    year = kiadas.chosenYear(slider, offered);
    var bars = [];
    values()[year].forEach(function(value, i) {
      if (value != null) bars.push({ name: data.countries[i], value: value });
    });
    bars.sort(function(a, b) {
      return b.value - a.value || a.name.localeCompare(b.name, 'hu');
    });
    chart.setOption({
      xAxis: { data: bars.map(function(bar) { return bar.name; }) },
      yAxis: { name: data.axisNames[column()] },
      series: [{
        name: data.names[category()] + ', ' + year,
        data: bars.map(function(bar) {
          return {
            name: bar.name, value: [bar.name, bar.value],
            itemStyle: bar.name === data.highlight ? { color: '#ff994d' } :
              data.groups.includes(bar.name) ? { color: '#999999' } : {}
          };
        })
      }]
    });
  });

  // Offers the years with a value for the chosen category in the chosen column,
  // at the chosen year or, if it isn't among them, at the nearest one. (As the
  // keys of an object, the years come in ascending order)
  function offer() {
    var byYear = values();
    offered = Object.keys(byYear).filter(function(y) {
      return byYear[y].some(function(value) { return value != null; });
    });
    kiadas.offerYears(slider, offered, year);
    slider.dispatchEvent(new Event('input'));
  }
  // The subgroup dropdown also changes whenever the main group does (see
  // country_filters())
  sub.addEventListener('change', offer);
  if (choice) choice.addEventListener('change', offer);
  offer();
  ready = true;
};

// What the render hooks of the charts of the countries over the years share, those
// of add_country_lines() and add_country_heatmap(), which call this with the chart's
// element `el`, the hook's `data` (see add_country_years() in charts.R, which
// describes what it does), and `draw`, which draws the values: at first, and again
// whenever the controls change what the chart shows, after hiding the tooltip (see
// kiadas.hideTip()). `draw` gets what to draw: `years`, those with a value for any
// country (as the keys of an object, they come in ascending order) or, in a
// country_contrast_chart() or a country_contrast_heatmap() (a contrast chart), for the
// reference and any other country; values(i), the
// values of the country at the position i among the countries of the data in each of
// those years (null where it has none), in a contrast chart the reference's values
// contrasted with them by the measure chosen with its radio buttons (see
// kiadas.contrast() in js/kiadas.js), compared with the value in the year they're
// compared with, while they're compared (`compared`: see kiadas.comparison() in
// js/kiadas.js), in a contrast chart by the method of the measure; `column`, the
// column chosen; and `d`, the data as they are for what
// the chart shows (see kiadas.viewData(), which the other parts of the chart use,
// once this has told them what it shows)
kiadas.countryYears = function(el, data, draw) {
  var chart = echarts.getInstanceByDom(el);
  var main = document.getElementById(data.mainId);
  var sub = document.getElementById(data.subId);
  var choice = data.columnId && document.getElementById(data.columnId);
  // In a contrast chart, the radio buttons of the measure of the contrast, and the
  // position of the reference among the countries of the data
  var contrast = data.contrastId && document.getElementById(data.contrastId);
  var reference = data.reference;
  // The values of the chosen category in the chosen column, by year, and the years
  // of the x axis
  var byYear = {}, years = [];
  // In a chart that switches, the comparison of the values with the base year,
  // chosen with its slider among the years of the x axis, or with the previous
  // year, as its radio buttons choose, which draws them again whenever that
  // changes (see kiadas.comparison() in js/kiadas.js). In a contrast chart, by the
  // method of the measure of the contrast: the differences by their differences,
  // and the ratios by their ratios
  var comparison = kiadas.comparison(chart, data, null, redraw, contrast && function() {
    return kiadas.checked(contrast);
  });

  // As in add_country_bars()
  function category() { return sub.value === 'Összesen' ? main.value : sub.value; }
  function column() { return choice ? kiadas.checked(choice) : data.columns[0]; }

  // What the chart shows (see kiadas.showView()): what the values are compared
  // with, the base year, and in a contrast chart, the measure of the contrast
  function view() {
    var shown = { display: comparison.display(), baseYear: comparison.baseYear() };
    if (contrast) shown.contrast = kiadas.checked(contrast);
    return shown;
  }

  // The data as they are for what the chart shows (see kiadas.viewData())
  function current() { return kiadas.viewData(data, view()); }

  // Draws the values, and in a chart that switches, or in a contrast chart, tells
  // the other parts of the chart what it shows, which they follow: its title, its
  // description for screen readers and its data files
  function redraw() {
    var compare = comparison.comparer(), measure = contrast && kiadas.checked(contrast);
    draw({
      years: years, column: column(), compared: !!compare, d: current(),
      values: function(i) {
        // The value in the year `y`, or in a contrast chart, the reference's value
        // contrasted with it (null where there's none)
        function valueIn(y) {
          var values = byYear[y];
          if (!values) return null;
          return measure ? kiadas.contrast(measure, values[reference], values[i]) :
            values[i];
        }
        return years.map(function(y) {
          return compare ? compare(y, valueIn(y), valueIn) : valueIn(y);
        });
      }
    });
    if (data.modes || data.contrasts) kiadas.showView(el, view());
  }

  // Takes the values of the chosen category in the chosen column, offers their
  // years on the slider of the base year, if any, and draws them
  function update() {
    byYear = kiadas.json(data.valuesId)[category()][column()];
    years = Object.keys(byYear).filter(function(y) {
      var values = byYear[y];
      if (contrast) {
        return values[reference] != null && data.positions.some(function(i) {
          return values[i] != null;
        });
      }
      return values.some(function(value) { return value != null; });
    });
    comparison.offer(years);
    redraw();
  }
  // The subgroup dropdown also changes whenever the main group does (see
  // country_filters()). After hiding the tooltip (see kiadas.hideTip())
  function change() {
    kiadas.hideTip(chart);
    update();
  }
  sub.addEventListener('change', change);
  if (choice) choice.addEventListener('change', change);
  // The measure of the contrast (and so the method of the comparison) doesn't
  // change the years
  if (contrast) {
    contrast.addEventListener('change', function() {
      kiadas.hideTip(chart);
      redraw();
    });
  }
  update();

  // In a chart that switches, or in a contrast chart, the values shown have their
  // own unit and decimals in the tooltip (see kiadas.modeTooltip())
  if (data.modes || data.contrasts) {
    var format = chart.getOption().tooltip[0].formatter;
    chart.setOption({ tooltip: { formatter: kiadas.modeTooltip(format, current) } });
  }
};

// The render hook of add_country_lines()
kiadas.countryLines = function(el, x, data) {
  var chart = echarts.getInstanceByDom(el);
  // The end of the y axis of the values, if any (see percent_axis_max() in
  // charts.R), which doesn't apply to comparing them, and the style of the line of
  // the x axis, which the line of 1 takes (see kiadas.markOne())
  var axisMax = chart.getOption().yAxis[0].max;
  var axisLine = chart.getOption().xAxis[0].axisLine.lineStyle;

  // The lines of the countries (see kiadas.countryYears()), with null where one has
  // no value, which ECharts leaves a gap for
  kiadas.countryYears(el, data, function(shown) {
    var yAxis = { name: shown.d.axisNames[shown.column] };
    if (data.modes || data.contrasts) {
      // The ratios needn't include 0, as they're compared with 1
      yAxis.scale = !!shown.d.scale;
      if (axisMax) yAxis.max = shown.compared ? null : axisMax;
    }
    var option = {
      xAxis: { data: shown.years },
      yAxis: yAxis,
      series: data.positions.map(function(i) {
        var values = shown.values(i);
        return { data: shown.years.map(function(y, j) { return [y, values[j]]; }) };
      })
    };
    // In a chart that compares the values, or contrasts them, the ratios are marked
    // off at 1 (see add_country_lines() in charts.R, and kiadas.markOne())
    if (data.modes || data.contrasts) kiadas.markOne(option, !!shown.d.markOne, axisLine);
    chart.setOption(option);
  });

  // The colours of the lines shown, by name (see add_country_lines()): given out
  // at once, and whenever a line is switched on or off in the legend. `selected`
  // is ECharts' map of the names switched on (true) and off (false) in the legend,
  // in which a name that's missing is on
  var colors = {};
  function recolor(selected) {
    var on = data.countries.filter(function(name) { return selected[name] !== false; });
    Object.keys(colors).forEach(function(name) {
      if (on.indexOf(name) < 0) delete colors[name];
    });
    on.forEach(function(name) {
      if (colors[name]) return;
      var used = Object.values(colors);
      colors[name] = name === data.highlight ? data.highlightColor :
        data.palette.find(function(color) { return used.indexOf(color) < 0; }) ||
        data.palette[used.length % data.palette.length];
    });
    chart.setOption({
      series: data.countries.map(function(name) {
        return colors[name] ? { color: colors[name] } : {};
      })
    });
  }
  recolor(chart.getOption().legend[0].selected || {});
  chart.on('legendselectchanged', function(e) { recolor(e.selected); });
};

// The render hook of add_country_heatmap()
kiadas.countryHeatmap = function(el, x, data) {
  var chart = echarts.getInstanceByDom(el);
  // The colour scale (see add_country_heatmap()), which this draws with the ticks
  // it's given (see kiadas.colorScale() in js/kiadas.js)
  var drawScale = kiadas.colorScale(chart, data.scale);

  // The cells of the countries (see kiadas.countryYears()), row by row, so that the
  // data files and the description list the rows in their order (see
  // add_download_menu()), but none where a country has no value, coloured by the
  // values themselves, up to the largest tick there may be, if any, or by the
  // comparisons, as are always the contrasts of a contrast heatmap (with
  // data.contrasts), which compare two values themselves (see add_country_heatmap())
  kiadas.countryYears(el, data, function(shown) {
    var cells = [];
    data.countries.forEach(function(name, r) {
      var row = shown.values(data.positions[r]);
      shown.years.forEach(function(year, j) {
        if (row[j] != null) cells.push({ yearchr: year, country: name, value: row[j] });
      });
    });
    var values = cells.map(function(cell) { return cell.value; });
    var diverging = shown.compared || !!data.contrasts;
    var coloring = diverging ?
      kiadas.divergingColoring(values, data.divergingColors, shown.d.ratioScale,
                               (shown.d.linear || []).indexOf(shown.column) >= 0) :
      kiadas.sequentialColoring(values, data.colors, data.scaleMax);
    chart.setOption({
      dataset: { source: cells },
      xAxis: { data: shown.years },
      yAxis: { name: shown.d.axisNames[shown.column] },
      visualMap: { pieces: coloring.pieces }
    });
    drawScale(coloring.ticks, false, diverging ? data.divergingStops : undefined);
  });
};

// The render hook of add_country_stacks()
kiadas.countryStacks = function(el, x, data) {
  var chart = echarts.getInstanceByDom(el);
  var main = document.getElementById(data.mainId);
  var choice = data.columnId && document.getElementById(data.columnId);
  var slider = document.getElementById(data.yearId);
  var option = chart.getOption();
  // The chosen year, the years offered, the names of the countries with a
  // column, whether each country is switched on in the legend (by name), and
  // whether the columns have been drawn at first (after which a new year means
  // that the controls or the legend changed it)
  var year = data.year, offered = [], drawn = [], on = {}, ready = false;
  var selected = option.legend[1].selected || {};
  data.countries.forEach(function(name) { on[name] = selected[name] !== false; });

  // The labels of the parts of the chosen whole, from the bottom of the stack up
  function parts() { return data.parts[main.value] || []; }
  function column() { return choice ? kiadas.checked(choice) : data.columns[0]; }
  // The values of each of the parts in the chosen column, by year
  function values() {
    var all = kiadas.json(data.valuesId);
    return parts().map(function(label) { return all[label][column()]; });
  }

  // 90 (vertical) if the widest of the names `names` (in bold, as that of the
  // highlighted country is) wouldn't fit in a column with 8px to spare, else 0.
  // The plot takes up 75% of the width of the chart, between the default
  // margins of the grid (15% on the left, 10% on the right)
  var context = document.createElement('canvas').getContext('2d');
  context.font = 'bold 12px ' + option.textStyle.fontFamily;
  function rotation(names) {
    var widest = Math.max.apply(null, names.map(function(name) {
      return context.measureText(name).width;
    }).concat(0));
    return widest + 8 > 0.75 * el.clientWidth / names.length ? 90 : 0;
  }

  // Draws the columns of the chosen year (see add_country_stacks())
  function draw() {
    var labels = parts(), byPart = values(), at = {}, shown = [];
    labels.forEach(function(label, k) { at[label] = k; });
    data.countries.forEach(function(name, j) {
      var i = data.positions[j];
      var has = byPart.some(function(byYear) {
        return byYear[year] && byYear[year][i] != null;
      });
      if (on[name] && has) shown.push({ name: name, position: i });
    });
    drawn = shown.map(function(country) { return country.name; });
    chart.setOption({
      xAxis: { data: drawn, axisLabel: { rotate: rotation(drawn) } },
      yAxis: { name: data.axisNames[column()] },
      legend: [{ data: labels.slice().reverse() }],
      // Those of the parts (the series of the countries come after them)
      series: data.labels.map(function(label) {
        var k = at[label];
        if (k === undefined) return { data: [] };
        var byYear = byPart[k][year] || [];
        return {
          color: data.palette[k % data.palette.length],
          data: shown.map(function(country) {
            var value = byYear[country.position];
            return { name: country.name,
                     value: [country.name, value == null ? null : value] };
          })
        };
      })
    });
  }

  // After hiding the tooltip (see kiadas.hideTip())
  slider.addEventListener('input', function() {
    if (ready) kiadas.hideTip(chart);
    year = kiadas.chosenYear(slider, offered);
    draw();
  });

  // Offers the years with a value for a part of the chosen whole in the chosen
  // column for a country switched on (or, if none is, for any country), at the
  // chosen year or, if it isn't among them, at the nearest one. (As the keys of
  // an object, the years come in ascending order)
  function offer() {
    var byPart = values();
    function covered(positions) {
      var has = {};
      byPart.forEach(function(byYear) {
        Object.keys(byYear).forEach(function(y) {
          if (positions.some(function(i) { return byYear[y][i] != null; })) {
            has[y] = true;
          }
        });
      });
      return Object.keys(has);
    }
    offered = covered(data.positions.filter(function(_, j) {
      return on[data.countries[j]];
    }));
    if (!offered.length) offered = covered(data.positions);
    kiadas.offerYears(slider, offered, year);
    slider.dispatchEvent(new Event('input'));
  }
  // The radio buttons follow the dropdown (see country_filters())
  main.addEventListener('change', offer);
  if (choice) choice.addEventListener('change', offer);
  // Whenever a country is switched on or off in the legend, by a click or by an
  // action of any kind, each of which has an event of its own (the parts' names
  // switch their parts on and off by themselves)
  ['legendselectchanged', 'legendselected', 'legendunselected', 'legendselectall',
   'legendinverseselect'].forEach(function(type) {
    chart.on(type, function(e) {
      var changed = false;
      data.countries.forEach(function(name) {
        var now = e.selected[name] !== false;
        if (now !== on[name]) {
          on[name] = now;
          changed = true;
        }
      });
      if (changed) offer();
    });
  });
  // The names of the countries fit in a new width differently
  window.addEventListener('resize', function() {
    chart.setOption({ xAxis: { axisLabel: { rotate: rotation(drawn) } } });
  });
  offer();
  ready = true;

  var format = kiadas.numberFormat(data.digits);
  chart.setOption({
    tooltip: {
      formatter: function(p) {
        if (p.value == null || p.value[1] == null) return '';
        return p.name + ', ' + year + '<br>' + p.marker + ' ' + p.seriesName +
          ': <b style="white-space: nowrap">' + format.format(p.value[1]) +
          data.unit + '</b>';
      }
    }
  });
};

// The columns of a country_waterfall_chart() in charts.R (see add_country_waterfall()
// there) in a year, of its main groups `rows`, each with its `name` and the `values`
// of the two countries, the second one's contrasted with the first one's by the
// measure `measure`: by their difference ('difference'), as a waterfall or, with
// `bars`, as bars, or by their ratio ('ratio'), as bars on a log axis. Each column has
// its `name`, the `values` of the two countries, their difference or ratio
// (`contrast`), and where it starts and ends (`start` and `end`). The main groups come
// in decreasing order of their contrasts (the equal ones in their order in `rows`, as
// sort() keeps the order of equal elements): the differences of a waterfall each from
// where the one before it ended, the first from 0, the bars of the differences each
// from 0, and those of the ratios from 1, where the two are on a par. The last column
// (with `total`) is that of their whole spending, the sums of their main groups, from
// 0 (or 1). Null unless every value is there and, for the ratios, positive, as a log
// axis can't show the others
kiadas.waterfallColumns = function(rows, measure, bars) {
  var ratios = measure === 'ratio';
  var complete = rows.every(function(row) {
    return row.values.every(function(v) { return v != null && (!ratios || v > 0); });
  });
  if (!complete) return null;
  // The second of `values` contrasted with the first, without the error of
  // floating-point arithmetic, which the data files would show where it doesn't cancel
  // out (as in the difference of two sums close to 100), and which would sort equal
  // contrasts by chance, as the values have far fewer digits (see country_data() in
  // charts.R): the difference to 10 decimals, the ratio to 12 significant digits
  function contrasted(values) {
    return ratios ? Number((values[1] / values[0]).toPrecision(12)) :
      Number((values[1] - values[0]).toFixed(10));
  }
  var columns = rows.map(function(row) {
    return { name: row.name, values: row.values, contrast: contrasted(row.values) };
  });
  columns.sort(function(a, b) { return b.contrast - a.contrast; });
  var level = 0;
  columns.forEach(function(c) {
    c.start = ratios ? 1 : bars ? 0 : level;
    c.end = ratios ? c.contrast : c.start + c.contrast;
    level += c.contrast;
  });
  // The whole spending of each country, the sum of its main groups, to 5 significant
  // digits, as that's how exact a sum of 10 values to 6 is (see country_data() in
  // charts.R): so relative to the total spending, it's 100, and the two differ by 0
  // (and their ratio is 1), not by the errors of rounding
  var wholes = [0, 1].map(function(j) {
    var sum = rows.reduce(function(sum, row) { return sum + row.values[j]; }, 0);
    return Number(sum.toPrecision(5));
  });
  var whole = contrasted(wholes);
  // In a waterfall, the steps end there, rather than as far from it as the errors of
  // rounding add up to (which would extend the axis below 0 for a hair, relative to
  // the total spending)
  if (!ratios && !bars && columns.length) columns[columns.length - 1].end = whole;
  columns.push({ name: 'Összesen', total: true, values: wholes, contrast: whole,
                 start: ratios ? 1 : 0, end: whole });
  return columns;
};

// The render hook of add_country_waterfall()
kiadas.countryWaterfall = function(el, x, data) {
  var chart = echarts.getInstanceByDom(el);
  var from = document.getElementById(data.fromId);
  // The dropdown of the second country or, if it's fixed, a hidden input of its name
  // (see country_waterfall_filters() in charts.R), whose value is read the same way
  var to = document.getElementById(data.toId);
  var choice = data.columnId && document.getElementById(data.columnId);
  // The radio buttons of the measure, if the chart shows the ratios too: 'difference'
  // or 'ratio'
  var contrast = data.contrastId && document.getElementById(data.contrastId);
  // The radio buttons of the display: 'waterfall' or 'bars'
  var display = document.getElementById(data.displayId);
  var slider = document.getElementById(data.yearId);
  var option = chart.getOption();
  // The options of the y axis as charts.R gives them, of a value axis. The axis of the
  // ratios is a log axis with the same options, given in full, as ECharts makes an
  // axis of another type anew, from the options it's then given alone
  var axis = option.yAxis[0];
  // The chosen year, the years offered, the names of the two countries drawn, what
  // each column drawn shows and by which measure (see draw()), and whether the
  // columns have been drawn at first (after which a new year means that the controls
  // changed it)
  var year = data.year, offered = [], names = [], drawn = [], measured = 'difference';
  var ready = false;

  function column() { return choice ? kiadas.checked(choice) : data.columns[0]; }
  function measure() { return contrast ? kiadas.checked(contrast) : 'difference'; }
  // The data as they are for the chosen measure, with the names of its axis (see
  // kiadas.viewData())
  function current() { return kiadas.viewData(data, { contrast: measure() }); }
  // The values of each main group in the chosen column, by year
  function values() {
    var all = kiadas.json(data.valuesId);
    return data.parts.map(function(label) { return all[label][column()]; });
  }
  // The positions of the two chosen countries among the countries of `data`
  function positions() {
    return [from, to].map(function(select) {
      return data.countries.indexOf(select.value);
    });
  }

  // A function that formats a value (with `key` 'value'), a difference of two
  // ('difference', with its sign) or their ratio ('ratio'), with at most the decimals
  // of data.digits for it (see kiadas.numberFormat()), followed by its unit
  function formatter(key) {
    var format = kiadas.numberFormat(data.digits[key], key === 'difference');
    return function(v) { return format.format(v) + data.suffixes[key]; };
  }
  var formats = { value: formatter('value'), difference: formatter('difference'),
                  ratio: formatter('ratio') };
  // What the two values contrasted by each measure are called, in the tooltip, in
  // the description for screen readers and in the header of the data files
  var contrastNames = { difference: 'Eltérés', ratio: 'Hányados' };

  // The labels of the columns (see add_country_waterfall()): a name broken into
  // lines up to 150px long, in the font of the labels, at most `count` of them, the
  // last one with all the words left (which ECharts cuts short, with an ellipsis,
  // as the labels are at most that long). As many lines as fit beside each other
  // in a column, 15px each, 4px apart from those of the next column (so that
  // ECharts hides none), but at least one and at most three. The plot takes up 75%
  // of the width of the chart, as in add_country_stacks()
  var context = document.createElement('canvas').getContext('2d');
  context.font = '12px ' + option.textStyle.fontFamily;
  function labels() {
    var room = 0.75 * el.clientWidth / (data.parts.length + 1);
    var count = Math.max(1, Math.min(3, Math.floor((room - 4) / 15)));
    return {
      width: 150, overflow: 'truncate', lineHeight: 15,
      formatter: function(name) {
        return name.split(' ').reduce(function(lines, word) {
          var last = lines[lines.length - 1];
          if (last != null && (lines.length === count ||
                               context.measureText(last + ' ' + word).width <= 150)) {
            lines[lines.length - 1] = last + ' ' + word;
          } else {
            lines.push(word);
          }
          return lines;
        }, []).join('\n');
      }
    };
  }

  // The colour of the column `c` (see draw())
  function color(c) {
    if (c.total) return data.colors.total;
    return c.end < c.start ? data.colors.down : data.colors.up;
  }

  // The name of a column of the data files, `name`, followed by the unit of
  // `key` (as in formatter()), if any
  function header(name, key) {
    return name + (data.units[key] ? ' [' + data.units[key] + ']' : '');
  }

  // Draws the columns of the two chosen countries in the chosen year, by the chosen
  // measure (see kiadas.waterfallColumns()), as the chosen display has them (the
  // ratios always as bars: see country_waterfall_filters() in charts.R), or none if a
  // value is missing (or for the ratios, isn't positive), and tells the other parts
  // of the chart what they show (see kiadas.showView()): the rows of its data files,
  // the header first (`table`), the description of its values for screen readers
  // (`described`), the display (`display`), whose kind of chart the description
  // names, and the measure (`contrast`)
  function draw() {
    measured = measure();
    var ratios = measured === 'ratio';
    var chosen = ratios ? 'bars' : kiadas.checked(display), bars = chosen === 'bars';
    var byPart = values(), at = positions();
    names = [from.value, to.value];
    var rows = data.parts.map(function(label, k) {
      var byYear = byPart[k][year] || [];
      return { name: data.names[k], values: at.map(function(i) { return byYear[i]; }) };
    });
    drawn = kiadas.waterfallColumns(rows, measured, bars) || [];
    var name = contrastNames[measured];
    // The second country (as Magyarország) first, as in the tooltip
    var table = [['Kategória', header(names[1], 'value'), header(names[0], 'value'),
                  header(name, measured)]];
    var described = [];
    drawn.forEach(function(c) {
      table.push([c.name, c.values[1], c.values[0], c.contrast]);
      described.push(c.name + ': ' + names[1] + ' ' + formats.value(c.values[1]) + ', ' +
                     names[0] + ' ' + formats.value(c.values[0]) + ', ' +
                     name.toLowerCase() + ' ' + formats[measured](c.contrast));
    });
    // The ratios on a log axis of base 2, so that a ratio and its inverse are as far
    // from 1, with round ratios as its ticks, which its labels and the lines across
    // the plot follow, and at which it ends (or else ECharts' own: see
    // kiadas.ratioTicks())
    var ends = drawn.map(function(c) { return c.end; });
    var ticks = ratios && drawn.length ?
      kiadas.ratioTicks(Math.min.apply(null, ends), Math.max.apply(null, ends)) : null;
    var custom = ticks ? ticks.values : null;
    chart.setOption({
      xAxis: { data: drawn.map(function(c) { return c.name; }), axisLabel: labels() },
      yAxis: Object.assign({}, axis, ratios ? {
        type: 'log', logBase: 2,
        min: ticks ? ticks.min : null, max: ticks ? ticks.max : null,
        axisLabel: Object.assign({}, axis.axisLabel, { customValues: custom }),
        axisTick: Object.assign({}, axis.axisTick, { customValues: custom })
      } : {}, { name: current().axisNames[column()] }),
      // In the order of the series (see country_waterfall_chart()): the line
      // through the ends of the columns (none between bars), their bases, and the
      // columns, with the line across the plot where they start from (see
      // kiadas.waterfallColumns())
      series: [
        { data: bars ? [] : drawn.map(function(c) { return c.end; }) },
        { data: drawn.map(function(c) { return c.start; }) },
        {
          data: drawn.map(function(c) {
            return { value: c.end - c.start, itemStyle: { color: color(c) } };
          }),
          markLine: { data: [{ yAxis: ratios ? 1 : 0 }] }
        }
      ]
    });
    kiadas.showView(el, { table: table, described: described, display: chosen,
                          contrast: measured });
  }

  // After hiding the tooltip (see kiadas.hideTip())
  slider.addEventListener('input', function() {
    if (ready) kiadas.hideTip(chart);
    year = kiadas.chosenYear(slider, offered);
    draw();
  });

  // Offers the years with a value for every main group for both chosen countries
  // in the chosen column, a positive one for the ratios (or, if there are none, the
  // chosen year alone), at the chosen year or, if it isn't among them, at the nearest
  // one. (As the keys of an object, the years come in ascending order)
  function offer() {
    var byPart = values(), at = positions(), ratios = measure() === 'ratio';
    offered = Object.keys(byPart[0]).filter(function(y) {
      return byPart.every(function(byYear) {
        return byYear[y] && at.every(function(i) {
          var v = byYear[y][i];
          return v != null && (!ratios || v > 0);
        });
      });
    });
    if (!offered.length) offered = [year];
    kiadas.offerYears(slider, offered, year);
    slider.dispatchEvent(new Event('input'));
  }
  from.addEventListener('change', offer);
  to.addEventListener('change', offer);
  if (choice) choice.addEventListener('change', offer);
  // As the ratios may not have all the years of the differences
  if (contrast) contrast.addEventListener('change', offer);
  // The display doesn't change the years offered. After hiding the tooltip (see
  // kiadas.hideTip())
  display.addEventListener('change', function() {
    kiadas.hideTip(chart);
    draw();
  });
  // The names of the main groups fit in a new width differently
  window.addEventListener('resize', function() {
    chart.setOption({ xAxis: { axisLabel: labels() } });
  });
  offer();
  ready = true;

  // The hovered column (see add_country_waterfall()): the second country (as
  // Magyarország) first, then the one it's compared with
  function bold(text) { return '<b style="white-space: nowrap">' + text + '</b>'; }
  chart.setOption({
    tooltip: {
      formatter: function(params) {
        var p = [].concat(params).find(function(p) { return p.seriesId === 'column'; });
        var c = p && drawn[p.dataIndex];
        if (!c) return '';
        return [
          p.marker + ' ' + c.name + ', ' + year,
          names[1] + ': ' + bold(formats.value(c.values[1])),
          names[0] + ': ' + bold(formats.value(c.values[0])),
          contrastNames[measured] + ': ' + bold(formats[measured](c.contrast))
        ].join('<br>');
      }
    }
  });
};

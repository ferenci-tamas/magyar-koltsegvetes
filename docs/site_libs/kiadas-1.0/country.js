// The parts of the charts of the countries, of country_chart(),
// country_lines_chart(), country_contrast_chart(), country_heatmap(),
// country_contrast_heatmap(), country_stack_chart() and country_grouped_chart() in
// charts.R: their bars, lines, cells and columns (countryBars, countryLines,
// countryHeatmap, countryStacks, countryGroupedBars). Each
// is the render hook of the function of charts.R that it's named after
// (add_country_bars() and so on), which describes what it does: htmlwidgets calls it
// with the chart's element `el`, its data `x`, and the hook's `data`. countryLines and
// countryHeatmap share what they have in common (countryYears). (The columns of a
// country_waterfall_chart() are in js/waterfall.js)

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
  function category() { return sub.value === 'Összes' ? main.value : sub.value; }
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

  // The tooltip names a group of countries with how many of its members its bar is
  // the average of (see kiadas.groupName())
  var format = chart.getOption().tooltip[0].formatter;
  chart.setOption({
    tooltip: {
      formatter: kiadas.lineTooltip(format.cfg, function(name) {
        return kiadas.groupName(name, data.groupMembers, values()[year]);
      })
    }
  });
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
  function category() { return sub.value === 'Összes' ? main.value : sub.value; }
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

  // The tooltip names a group of countries with how many of its members its value in
  // the hovered year is the average of and, comparing the values with another year,
  // how many in that year, if not as many (see kiadas.groupName()). The year of a
  // point is the first element of its data, or in a heatmap, the year of its row
  var format = chart.getOption().tooltip[0].formatter;
  format = kiadas.lineTooltip(format.cfg, function(name, p) {
    var y = Array.isArray(p.value) ? p.value[0] : p.value.yearchr;
    var display = comparison.display() || '', earlier, when;
    if (display.indexOf('relative') === 0) {
      earlier = byYear[comparison.baseYear()] || null;
      when = 'a bázisévben';
    } else if (display.indexOf('previous') === 0) {
      earlier = byYear[String(Number(y) - 1)] || null;
      when = 'az előző évben';
    }
    return kiadas.groupName(name, data.groupMembers, byYear[y], earlier, when);
  });
  // In a chart that switches, or in a contrast chart, the values shown have their
  // own unit and decimals in the tooltip (see kiadas.modeTooltip())
  if (data.modes || data.contrasts) format = kiadas.modeTooltip(format, current);
  chart.setOption({ tooltip: { formatter: format } });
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

  // A group of countries is named with how many of its members its value of the
  // part is the average of (see kiadas.groupName())
  var format = kiadas.numberFormat(data.digits);
  chart.setOption({
    tooltip: {
      formatter: function(p) {
        if (p.value == null || p.value[1] == null) return '';
        var byYear = kiadas.json(data.valuesId)[p.seriesName][column()];
        return kiadas.groupName(p.name, data.groupMembers, byYear[year]) + ', ' + year +
          '<br>' + p.marker + ' ' + p.seriesName + ': <b style="white-space: nowrap">' +
          format.format(p.value[1]) + data.unit + '</b>';
      }
    }
  });
};

// The render hook of add_country_grouped_bars()
kiadas.countryGroupedBars = function(el, x, data) {
  var chart = echarts.getInstanceByDom(el);
  var main = document.getElementById(data.mainId);
  var choice = data.columnId && document.getElementById(data.columnId);
  var slider = document.getElementById(data.yearId);
  var option = chart.getOption();
  // The chosen year, the years offered, how many groups are drawn, whether each
  // country is switched on in the legend of the countries (by name), the colours of
  // those switched on (by name), and whether the bars have been drawn at first
  // (after which a new year means that the controls or the legends changed it)
  var year = data.year, offered = [], count = 0, on = {}, colors = {}, ready = false;
  var selected = option.legend[1].selected || {};
  data.countries.forEach(function(name) { on[name] = selected[name] !== false; });

  // As in add_country_stacks()
  function parts() { return data.parts[main.value] || []; }
  function column() { return choice ? kiadas.checked(choice) : data.columns[0]; }
  function values() {
    var all = kiadas.json(data.valuesId);
    return parts().map(function(label) { return all[label][column()]; });
  }

  // Gives each country switched on a colour of its own, which it keeps while it's
  // on, and takes back those of the countries switched off, as kiadas.countryLines()
  // colours the lines (see add_country_grouped_bars())
  function recolor() {
    Object.keys(colors).forEach(function(name) {
      if (!on[name]) delete colors[name];
    });
    data.countries.forEach(function(name) {
      if (!on[name] || colors[name]) return;
      var used = Object.values(colors);
      colors[name] = name === data.highlight ? data.highlightColor :
        data.palette.find(function(color) { return used.indexOf(color) < 0; }) ||
        data.palette[used.length % data.palette.length];
    });
  }

  // The labels of the groups, as those of the columns of a waterfall chart (see
  // kiadas.waterfall() in js/waterfall.js): a name broken into lines up to 150px
  // long, in the font of the labels, at most `lines` of them, the last one with all
  // the words left (which ECharts cuts short, with an ellipsis, as the labels are at
  // most that long). As many lines as fit beside each other in a group (of `count`),
  // 15px each, 4px apart from those of the next group (so that ECharts hides none),
  // but at least one and at most three. The plot takes up 75% of the width of the
  // chart, as in add_country_stacks()
  var context = document.createElement('canvas').getContext('2d');
  context.font = '12px ' + option.textStyle.fontFamily;
  function groupLabels() {
    var room = 0.75 * el.clientWidth / count;
    var lines = Math.max(1, Math.min(3, Math.floor((room - 4) / 15)));
    return {
      width: 150, overflow: 'truncate', lineHeight: 15,
      formatter: function(name) {
        return name.split(' ').reduce(function(broken, word) {
          var last = broken[broken.length - 1];
          if (last != null && (broken.length === lines ||
                               context.measureText(last + ' ' + word).width <= 150)) {
            broken[broken.length - 1] = last + ' ' + word;
          } else {
            broken.push(word);
          }
          return broken;
        }, []).join('\n');
      }
    };
  }

  // Draws the bars of the chosen year (see add_country_grouped_bars()): a group for
  // each part switched on in the legend of the parts with a value for a country
  // switched on, and in it the bars of those countries, each in its colour, and lists
  // the parts of the chosen whole in the legend of the parts. ECharts keeps whether
  // each part is switched on in that legend, also while it doesn't list it, as another
  // whole is chosen
  function draw() {
    var labels = parts(), byPart = values(), groups = [];
    var picked = chart.getOption().legend[0].selected || {};
    var shown = data.positions.filter(function(_, j) { return on[data.countries[j]]; });
    labels.forEach(function(label, k) {
      var byYear = byPart[k][year];
      if (picked[label] !== false && byYear &&
          shown.some(function(i) { return byYear[i] != null; })) {
        groups.push({ name: data.names[label], values: byYear });
      }
    });
    count = groups.length;
    recolor();
    chart.setOption({
      xAxis: { data: groups.map(function(group) { return group.name; }),
               axisLabel: groupLabels() },
      yAxis: { name: data.axisNames[column()] },
      legend: [{ data: labels }],
      // Those of the countries (those of the parts and of the line of 0 come after
      // them)
      series: data.countries.map(function(name, j) {
        if (!on[name]) return { data: [] };
        var i = data.positions[j];
        return {
          color: colors[name],
          data: groups.map(function(group) {
            var value = group.values[i];
            return { name: group.name, value: [group.name, value == null ? null : value] };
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
  // chosen year or, if it isn't among them, at the nearest one, as in
  // add_country_stacks(). (As the keys of an object, the years come in ascending
  // order)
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
  // Whenever a part or a country is switched on or off in a legend, by a click or
  // by an action of any kind, each of which has an event of its own, as in
  // add_country_stacks(). (The years offered only depend on the countries, but the
  // groups drawn on the parts too)
  ['legendselectchanged', 'legendselected', 'legendunselected', 'legendselectall',
   'legendinverseselect'].forEach(function(type) {
    chart.on(type, function(e) {
      data.countries.forEach(function(name) { on[name] = e.selected[name] !== false; });
      offer();
    });
  });
  // The names of the parts fit in a new width differently
  window.addEventListener('resize', function() {
    chart.setOption({ xAxis: { axisLabel: groupLabels() } });
  });
  offer();
  ready = true;

  // The hovered group: the part and the year, then each country with a value, a
  // group of countries named with how many of its members its value is the average
  // of (see kiadas.groupName()), from the values of the part, by its name
  var format = kiadas.numberFormat(data.digits);
  chart.setOption({
    tooltip: {
      formatter: function(params) {
        params = [].concat(params).filter(function(p) {
          return p.value != null && p.value[1] != null;
        });
        if (!params.length) return '';
        var label = parts().find(function(l) { return data.names[l] === params[0].name; });
        var byYear = label ? kiadas.json(data.valuesId)[label][column()][year] : null;
        return params[0].name + ', ' + year + '<br>' + params.map(function(p) {
          return p.marker + ' ' + kiadas.groupName(p.seriesName, data.groupMembers, byYear) +
            ': <b style="white-space: nowrap">' + format.format(p.value[1]) + data.unit +
            '</b>';
        }).join('<br>');
      }
    }
  });
};

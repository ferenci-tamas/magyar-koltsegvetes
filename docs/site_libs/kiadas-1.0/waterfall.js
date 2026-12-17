// The parts of the waterfall charts, of country_waterfall_chart() in charts.R, which
// compares two countries in a year, and of year_waterfall_chart(), which compares two
// years of Hungary: their columns, computed by a function of their own
// (waterfallColumns), what they draw alike (waterfall), and the data hook of each
// (countryWaterfall, yearWaterfall), the render hook of the function of charts.R that
// it's named after (add_country_waterfall() and add_year_waterfall()), which describes
// what it does: htmlwidgets calls it with the chart's element `el`, its data `x`, and
// the hook's `data`

// The columns of a waterfall chart (see add_country_waterfall() in charts.R), of its
// main groups `rows`, each with its `name` and the `values` of the two compared (as two
// countries in a year), the second one's contrasted with the first one's by the
// measure `measure`: by their difference ('difference'), as a waterfall or, with
// `bars`, as bars, or by their ratio ('ratio'), as bars on a log axis. Each column has
// its `name`, the `values` of the two compared, their difference or ratio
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
  // The whole spending of each of the two, the sum of its main groups, to 5
  // significant digits, as that's how exact a sum of a few dozen values to 6 is (see
  // country_data() in charts.R): so relative to the total spending, it's 100, and the
  // two differ by 0 (and their ratio is 1), not by the errors of rounding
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

// What the data hooks of the waterfall charts share (see add_country_waterfall() in
// charts.R, which describes what they draw), which call this with the chart's element
// `el`, the hook's `data`, and `compared`, a function of the chosen column that tells
// what the hook's own controls have the chart compare in it: the main groups, `rows`,
// each with its `name` and the `values` of the two compared, the second one's (as
// Magyarország) contrasted with the first one's (see kiadas.waterfallColumns()); the
// names of the two, `names`, and as the tooltip names them, `labels` (by default
// `names`: see kiadas.groupName()); and what follows the name of the hovered column in the
// first line of the tooltip, `caption` (as ', 2024', the year in which two countries
// are compared). This follows the radio buttons of the display, drawing the columns
// anew whenever it changes, and labels the columns, as the width of the chart has
// them, and sets up the tooltip. Returns the functions that the hook uses: `draw`,
// which draws the columns of what's compared now (the hook calls it at first, and
// whenever its controls change that), and `column` and `measure`, the column and the
// measure chosen with the radio buttons (if any)
kiadas.waterfall = function(el, data, compared) {
  var chart = echarts.getInstanceByDom(el);
  var choice = data.columnId && document.getElementById(data.columnId);
  // The radio buttons of the measure, if the chart shows the ratios too: 'difference'
  // or 'ratio'
  var contrast = data.contrastId && document.getElementById(data.contrastId);
  // The radio buttons of the display: 'waterfall' or 'bars'
  var display = document.getElementById(data.displayId);
  var option = chart.getOption();
  // The options of the y axis as charts.R gives them, of a value axis. The axis of the
  // ratios is a log axis with the same options, given in full, as ECharts makes an
  // axis of another type anew, from the options it's then given alone
  var axis = option.yAxis[0];
  // The names of the two compared, also as the tooltip names them, and the caption of
  // the tooltip, as drawn, what each column drawn shows and by which measure (see
  // draw()), and how many columns the main groups and their total make (drawn or not)
  var names = [], tooltipNames = [], caption = '', drawn = [], measured = 'difference';
  var count = 1;

  function column() { return choice ? kiadas.checked(choice) : data.columns[0]; }
  function measure() { return contrast ? kiadas.checked(contrast) : 'difference'; }
  // The data as they are for the chosen measure, with the names of its axis (see
  // kiadas.viewData())
  function current() { return kiadas.viewData(data, { contrast: measure() }); }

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
  // lines up to 150px long, in the font of the labels, at most `lines` of them, the
  // last one with all the words left (which ECharts cuts short, with an ellipsis,
  // as the labels are at most that long). As many lines as fit beside each other
  // in a column (of `count`), 15px each, 4px apart from those of the next column (so
  // that ECharts hides none), but at least one and at most three. The plot takes up
  // 75% of the width of the chart, as in add_country_stacks()
  var context = document.createElement('canvas').getContext('2d');
  context.font = '12px ' + option.textStyle.fontFamily;
  function labels() {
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

  // Draws the columns of what's compared in the chosen column (see `compared`), by
  // the chosen measure (see kiadas.waterfallColumns()), as the chosen display has them
  // (the ratios always as bars: see waterfall_filters() in charts.R), or none
  // if a value is missing (or for the ratios, isn't positive), and tells the other
  // parts of the chart what they show (see kiadas.showView()): the rows of its data
  // files, the header first (`table`), the description of its values for screen
  // readers (`described`), the display (`display`), whose kind of chart the
  // description names, and the measure (`contrast`)
  function draw() {
    measured = measure();
    var ratios = measured === 'ratio';
    var chosen = ratios ? 'bars' : kiadas.checked(display), bars = chosen === 'bars';
    var shown = compared(column());
    names = shown.names;
    tooltipNames = shown.labels || names;
    caption = shown.caption || '';
    count = shown.rows.length + 1;
    drawn = kiadas.waterfallColumns(shown.rows, measured, bars) || [];
    var name = contrastNames[measured];
    // The second of the two (as Magyarország) first, as in the tooltip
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

  // The display doesn't change what's compared. After hiding the tooltip (see
  // kiadas.hideTip())
  display.addEventListener('change', function() {
    kiadas.hideTip(chart);
    draw();
  });
  // The names of the main groups fit in a new width differently
  window.addEventListener('resize', function() {
    chart.setOption({ xAxis: { axisLabel: labels() } });
  });

  // The hovered column (see add_country_waterfall()): the second of the two (as
  // Magyarország) first, then the one it's compared with
  function bold(text) { return '<b style="white-space: nowrap">' + text + '</b>'; }
  chart.setOption({
    tooltip: {
      formatter: function(params) {
        var p = [].concat(params).find(function(p) { return p.seriesId === 'column'; });
        var c = p && drawn[p.dataIndex];
        if (!c) return '';
        return [
          p.marker + ' ' + c.name + caption,
          tooltipNames[1] + ': ' + bold(formats.value(c.values[1])),
          tooltipNames[0] + ': ' + bold(formats.value(c.values[0])),
          contrastNames[measured] + ': ' + bold(formats[measured](c.contrast))
        ].join('<br>');
      }
    }
  });

  return { draw: draw, column: column, measure: measure };
};

// The render hook of add_country_waterfall()
kiadas.countryWaterfall = function(el, x, data) {
  var chart = echarts.getInstanceByDom(el);
  var from = document.getElementById(data.fromId);
  // The dropdown of the second country or, if it's fixed, a hidden input of its name
  // (see country_waterfall_filters() in charts.R), whose value is read the same way
  var to = document.getElementById(data.toId);
  var choice = data.columnId && document.getElementById(data.columnId);
  var contrast = data.contrastId && document.getElementById(data.contrastId);
  var slider = document.getElementById(data.yearId);
  // The chosen year, the years offered, and whether the columns have been drawn at
  // first (after which a new year means that the controls changed it)
  var year = data.year, offered = [], ready = false;

  // The values of each main group in the column `column`, by year
  function values(column) {
    var all = kiadas.json(data.valuesId);
    return data.parts.map(function(label) { return all[label][column]; });
  }
  // The positions of the two chosen countries among the countries of `data`
  function positions() {
    return [from, to].map(function(select) {
      return data.countries.indexOf(select.value);
    });
  }

  // The two countries' values of each main group in the chosen year (see
  // kiadas.waterfall()), and as the tooltip names the two, a group of countries with
  // how many of its members have a value of every main group in the year, of which
  // its values are the averages (see kiadas.groupName())
  var waterfall = kiadas.waterfall(el, data, function(column) {
    var byPart = values(column), at = positions();
    var every = data.countries.map(function(_, i) {
      return byPart.every(function(byYear) {
        return byYear[year] && byYear[year][i] != null;
      }) ? true : null;
    });
    return {
      names: [from.value, to.value], caption: ', ' + year,
      labels: [from.value, to.value].map(function(name) {
        return kiadas.groupName(name, data.groupMembers, every);
      }),
      rows: data.parts.map(function(label, k) {
        var byYear = byPart[k][year] || [];
        return { name: data.names[k], values: at.map(function(i) { return byYear[i]; }) };
      })
    };
  });

  // After hiding the tooltip (see kiadas.hideTip())
  slider.addEventListener('input', function() {
    if (ready) kiadas.hideTip(chart);
    year = kiadas.chosenYear(slider, offered);
    waterfall.draw();
  });

  // Offers the years with a value for every main group for both chosen countries
  // in the chosen column, a positive one for the ratios (or, if there are none, the
  // chosen year alone), at the chosen year or, if it isn't among them, at the nearest
  // one. (As the keys of an object, the years come in ascending order)
  function offer() {
    var byPart = values(waterfall.column()), at = positions();
    var ratios = waterfall.measure() === 'ratio';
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
  offer();
  ready = true;
};

// The render hook of add_year_waterfall()
kiadas.yearWaterfall = function(el, x, data) {
  var chart = echarts.getInstanceByDom(el);
  // The rows of HURawData, and the values of the columns that the chart reads (see
  // hu_values() in charts.R)
  var hu = kiadas.json(data.rowsId), columns = {};
  Object.keys(data.valuesIds).forEach(function(column) {
    columns[column] = kiadas.json(data.valuesIds[column]);
  });
  var classification = document.getElementById(data.classificationId);
  var type = document.getElementById(data.typeId);
  var choice = data.columnId && document.getElementById(data.columnId);
  var contrast = data.contrastId && document.getElementById(data.contrastId);
  // The sliders of the year compared with and of the year examined, the years chosen
  // with them, in that order, the years they offer, and whether the columns have been
  // drawn at first (after which the controls change what they show)
  var sliders = [data.fromId, data.toId].map(function(id) {
    return document.getElementById(id);
  });
  var years = data.years.slice(), offered = [], ready = false;

  // The main groups of the chosen classification: their `labels` and `names`
  function parts() {
    return data.parts[kiadas.checked(classification)] || { labels: [], names: [] };
  }
  // The values of each of them of the chosen type of data in the column `column`, by
  // year
  function values(column) {
    var typeLabel = kiadas.checked(type);
    return parts().labels.map(function(label) {
      var byYear = {};
      ((hu.groups[label] || {})[typeLabel] || []).forEach(function(i) {
        byYear[hu.yearchr[i]] = columns[column][i];
      });
      return byYear;
    });
  }

  // The values of each main group in the two chosen years, each named by its year
  // (see kiadas.waterfall())
  var waterfall = kiadas.waterfall(el, data, function(column) {
    var shown = parts(), byPart = values(column);
    return {
      names: years.slice(), caption: '',
      rows: shown.labels.map(function(_, k) {
        return { name: shown.names[k],
                 values: years.map(function(y) { return byPart[k][y]; }) };
      })
    };
  });

  // After hiding the tooltip (see kiadas.hideTip())
  sliders.forEach(function(slider, j) {
    slider.addEventListener('input', function() {
      kiadas.hideTip(chart);
      years[j] = kiadas.chosenYear(slider, offered);
      waterfall.draw();
    });
  });

  // Offers the years with a value for every main group in the chosen column, a
  // positive one for the ratios (or, if there are none, the chosen years alone), on
  // both sliders, each at its year or, if it isn't among them, at the nearest one, but
  // two different years kept apart (see kiadas.pairPositions()), and draws the columns,
  // after hiding the tooltip once they have been drawn at first. (As the keys of an
  // object, the years come in ascending order)
  function offer() {
    if (ready) kiadas.hideTip(chart);
    var byPart = values(waterfall.column()), ratios = waterfall.measure() === 'ratio';
    var all = {};
    byPart.forEach(function(byYear) {
      Object.keys(byYear).forEach(function(y) { all[y] = true; });
    });
    offered = Object.keys(all).filter(function(y) {
      return byPart.every(function(byYear) {
        var v = byYear[y];
        return v != null && (!ratios || v > 0);
      });
    });
    if (!offered.length) {
      offered = years.filter(function(y, j) { return years.indexOf(y) === j; })
        .sort(function(a, b) { return a - b; });
    }
    var at = kiadas.pairPositions(offered, years);
    sliders.forEach(function(slider, j) {
      slider.max = offered.length - 1;
      slider.value = at[j];
      years[j] = kiadas.chosenYear(slider, offered);
    });
    waterfall.draw();
  }
  // The radio buttons of the type of data follow those of the classification, so
  // these change whenever that does (see filter_radio_dependent() in charts.R)
  type.addEventListener('change', offer);
  if (choice) choice.addEventListener('change', offer);
  // As the ratios may not have all the years of the differences
  if (contrast) contrast.addEventListener('change', offer);
  offer();
  ready = true;
};

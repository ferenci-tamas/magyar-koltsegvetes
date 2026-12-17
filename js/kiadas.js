// The page's own JavaScript: the `kiadas` object that the charts of kiadas.qmd
// and their filters use (see charts.R, which makes them). This file makes it, with
// what the charts share; the other files of js/ add the code of their parts to it
// (see kiadas_dependency in charts.R, which loads them in the head of the page, in
// order: this and filters.js at once, so that they're there before the scripts of
// the filters run, and the others deferred, as are the libraries of the charts, so
// that they're there before the charts are rendered)
window.kiadas = (function() {
  // The data that the charts held back by defer() need from files of their own, by
  // the charts' elements; the ids of all those data; the promises of the data being
  // loaded (see load()), and the data loaded (see provide()), by their ids
  var needs = new Map(), wanted = {}, loading = {}, provided = {};
  // Whether the page has been read, and so its deferred scripts have run:
  // htmlwidgets, ECharts and the code of the charts (see widget_tags() in charts.R)
  var pageRead = false;
  document.addEventListener('DOMContentLoaded', function() { pageRead = true; });

  // Renders the charts `els` that defer() held back, unless they have been since:
  // htmlwidgets renders each widget of echarts4r's class that it hasn't yet. Until
  // the page has been read, it does so once it has (on DOMContentLoaded), as the
  // libraries of the charts aren't all there before, and it would otherwise also
  // render the widgets read since that defer() hasn't held back yet, and run the code
  // of the charts before the elements it uses are read
  function render(els) {
    els = els.filter(function(el) { return el.classList.contains('kiadas-deferred'); });
    if (!els.length) return;
    els.forEach(function(el) {
      if (observer) observer.unobserve(el);
      var shown = el.querySelector('.kiadas-note');
      if (shown) shown.remove();
      el.classList.replace('kiadas-deferred', 'echarts4r');
    });
    if (pageRead) HTMLWidgets.staticRender();
  }

  // Writes `text` in the place of the chart `el`, until it's rendered
  function note(el, text) {
    var p = el.querySelector('.kiadas-note');
    if (!p) {
      p = document.createElement('p');
      p.className = 'kiadas-note text-body-secondary text-center pt-5';
      el.appendChild(p);
    }
    p.textContent = text;
  }

  // Renders the charts `els` that defer() held back: those whose data are there at
  // once, and the others once their data have arrived, saying so in their place
  // meanwhile (or that their data couldn't be loaded)
  function request(els) {
    var ready = [];
    els.forEach(function(el) {
      if (observer) observer.unobserve(el);
      var missing = (needs.get(el) || []).filter(function(id) { return !(id in provided); });
      if (!missing.length) {
        ready.push(el);
        return;
      }
      note(el, 'Az adatok betöltése…');
      Promise.all(missing.map(load)).then(function() { render([el]); }, function() {
        note(el, 'Az ábra adatait nem sikerült betölteni.');
      });
    });
    render(ready);
  }

  // Loads the data with the id `id` from their file, which Quarto has copied beside
  // the page's other libraries, and the page links to in its head (see
  // country_values_dependency() in charts.R): a script, which registers them with
  // provide(), as browsers refuse to fetch a file for a page opened from the disk,
  // but load scripts. Once, however often it's called: a promise of their arrival,
  // which if they can't be loaded, the next call makes anew
  function load(id) {
    if (!loading[id]) {
      loading[id] = new Promise(function(resolve, reject) {
        var script = document.createElement('script');
        script.onload = function() {
          if (id in provided) resolve();
          else reject(new Error('The file of the data ' + id + ' has none'));
        };
        script.onerror = function() {
          reject(new Error("The file of the data " + id + " couldn't be loaded"));
        };
        script.src = document.getElementById(id + '-data-attachment').href;
        document.head.appendChild(script);
      });
      loading[id].catch(function() { delete loading[id]; });
    }
    return loading[id];
  }

  // Each when it comes within a screen's height of the viewport
  var observer = window.IntersectionObserver && new IntersectionObserver(function(entries) {
    request(entries.filter(function(e) { return e.isIntersecting; })
      .map(function(e) { return e.target; }));
  }, { rootMargin: '100% 0px' });
  // And all that are left before printing, as they'd be missing from the printout
  // (but for those whose data are still loading, which it can't wait for)
  window.addEventListener('beforeprint', function() {
    request(Array.from(document.querySelectorAll('.kiadas-deferred')));
  });
  // The data that the charts held back need are loaded once the page has loaded, as
  // soon as the browser is idle, so that they're there by the time those charts come
  // near or the page is printed, without delaying the page itself
  window.addEventListener('load', function() {
    function start() {
      Object.keys(wanted).forEach(function(id) { load(id).catch(function() {}); });
    }
    if (window.requestIdleCallback) requestIdleCallback(start, { timeout: 5000 });
    else setTimeout(start, 1000);
  });
  // The data read so far from the elements of JSON of the page, by their ids (see
  // json() below)
  var parsed = {};
  // What the controls of each chart of the Hungarian categories leave of its data, by
  // the chart's element (see showView() below)
  var views = new WeakMap();
  // The formats of numbers made so far (see numberFormat() below)
  var formats = {};

  return {
    // Renders the chart with the id `id` only once it comes within a screen's height
    // of the viewport (or before printing), and the data with the ids `data` (if
    // any) have been loaded from their files (see load()). Until then htmlwidgets
    // skips it, as this takes the class of echarts4r's widgets from it, before
    // htmlwidgets renders the widgets of the page. (Where the browser can't tell when
    // it comes near, it's rendered as soon as its data are there)
    defer: function(id, data) {
      var el = document.getElementById(id);
      el.classList.replace('echarts4r', 'kiadas-deferred');
      needs.set(el, data || []);
      (data || []).forEach(function(d) { wanted[d] = true; });
      if (observer) observer.observe(el); else request([el]);
    },
    // Registers the data with the id `id`, `data`, as their file does as it's loaded
    // (see load())
    provide: function(id, data) {
      provided[id] = data;
    },
    // Tells the parts of the chart `el` what its controls leave of its data: `view`,
    // with the rows of each of its groups (each slot of a part, type of data or
    // category, in the order of its datasets), `groups`, their names (the parts',
    // types' or categories', null for an empty slot), `names`, all the rows in that
    // order, `rows`, and in relative mode the base year, `baseYear` (else null). The
    // chart's data hook, kiadas.categoryData() or kiadas.planActualData(), calls
    // this whenever they change, once it has drawn them. The rows are those of the
    // data, not divided by the base year, nor without the years switched off in a
    // legend. kiadas.categoryData() also tells what the chart shows, `display`:
    // null for the values themselves, 'relative' or 'previous' for their ratios to
    // the base year or to the previous year, and 'relativeDifference' or
    // 'previousDifference' for their differences from those; and gives the rows as
    // the chart plots them (divided by the year they're compared with, or less it),
    // `plotted`. A country_lines_chart() or a country_heatmap() that switches
    // between the values and comparing them (see kiadas.countryYears() in
    // js/country.js) only tells what it shows, `display`, and the base year, as its
    // other parts only need those, and a country_contrast_chart() or a
    // country_contrast_heatmap() also the measure of the contrast it shows,
    // `contrast`: 'ratio' or 'difference'.
    // A country_waterfall_chart() (see kiadas.waterfall() in js/waterfall.js) gives the
    // rows of the table of the data it shows, the header first, `table`, which its
    // data files then have, and the description of its values for screen readers,
    // `described` (a list of its parts), as they can't be read from its series; and
    // tells what it shows, `display`: 'waterfall' or 'bars', and by which measure,
    // `contrast`: 'difference' or 'ratio'
    showView: function(el, view) {
      views.set(el, view);
      el.dispatchEvent(new CustomEvent('filter', { detail: view }));
    },
    // Calls fn with what the controls of the chart `el` leave of its data (see
    // showView()): at once, if the chart has been drawn, and whenever it changes.
    // Then fn also gets `true`, as several parts of the chart change it at once, so
    // they set its options with ECharts' lazyUpdate, which draws it only once, in the
    // next frame (still before the browser shows it), and not after each of them
    onFilter: function(el, fn) {
      if (views.has(el)) fn(views.get(el), false);
      el.addEventListener('filter', function(e) { fn(e.detail, true); });
    },
    // The data `data` of a render hook of the chart `el` as they are for what it
    // shows now: a chart that switches between the values and comparing them (see
    // category_chart() and country_lines_chart() in charts.R) tells which
    // comparison it shows with its view's `display` (see showView()), as a
    // country_waterfall_chart() tells whether it shows a waterfall or bars, and
    // data.modes has, by those, the data that differ then; a
    // country_contrast_chart() or a country_contrast_heatmap() (and a
    // country_waterfall_chart() that shows the ratios too) also tells the measure
    // of the contrast it shows (see viewData()). A function that returns them, kept up to date with the view (by
    // onFilter(), so a hook calls this before it calls onFilter() itself, whose
    // functions then get it updated)
    modeData: function(el, data) {
      if (!data.modes && !data.contrasts) return function() { return data; };
      var current = data;
      kiadas.onFilter(el, function(view) { current = kiadas.viewData(data, view); });
      return function() { return current; };
    },
    // The data `data` of a render hook as they are for the view `view` of its chart
    // (see showView()): with those of the measure of the contrast it shows,
    // view.contrast, if they differ by that (data.contrasts has them by the measure,
    // in a country_contrast_chart() or a country_contrast_heatmap() in charts.R), and
    // then with those of the comparison it shows, view.display, if they differ by that
    // (the `modes` of the data so far has them by the comparison, so a measure may
    // have its own)
    viewData: function(data, view) {
      var measured = view.contrast && data.contrasts && data.contrasts[view.contrast];
      var d = measured ? Object.assign({}, data, measured) : data;
      var differing = view.display && d.modes && d.modes[view.display];
      return differing ? Object.assign({}, d, differing) : d;
    },
    // The value `reference` (of the reference country of a country_contrast_chart()
    // or a country_contrast_heatmap() in charts.R) contrasted with `value` (of another
    // country) by the measure `measure`: their ratio ('ratio'), null unless `value` is
    // positive, or their difference ('difference', see difference()); null if either
    // is missing
    contrast: function(measure, reference, value) {
      if (reference == null || value == null) return null;
      if (measure === 'difference') return kiadas.difference(reference, value);
      return value > 0 ? reference / value : null;
    },
    // `a` less `b`, two values of the data (or their differences), without the error
    // of floating-point arithmetic, which the data files would show where it doesn't
    // cancel out (as 16 - 15.6649 is 0.33510000000000062, which they would write as
    // 0,335100000000001): rounded to the 12th significant digit of the larger of the
    // two. The error is relative to that, however close the two are, and stays well
    // below it, while the values have far fewer digits (see country_data() and
    // round_for_chart() in charts.R), which all stay: so the difference is the one of
    // their decimals, exactly (as near as a number of JavaScript gets to it)
    difference: function(a, b) {
      var size = Math.max(Math.abs(a), Math.abs(b));
      if (!(size > 0) || !isFinite(size)) return a - b;
      var decimals = 11 - Math.floor(Math.log10(size));
      return Number((a - b).toFixed(Math.min(Math.max(decimals, 0), 100)));
    },
    // The comparison of the values of a chart with those of a base year or of the
    // previous year, with the controls of comparison_filters() in charts.R, which
    // the chart's data hook (kiadas.categoryData(), or kiadas.countryYears() in
    // js/country.js) sets up with its `data`: the slider of the base year with the
    // id data.baseId (without it, the values aren't compared), at first at
    // data.year, among the years `years` (or that year alone, if it's null) until
    // offer() offers others; the radio buttons with the id data.modeId, which switch
    // between the values and comparing them with the base year or with the previous
    // year (without them, the values are always compared with the base year); and
    // those with the id data.methodId, which switch between comparing them by their
    // ratios and by their differences (without them, by their ratios), unless
    // `methodOf` is given, a function that returns the method instead ('ratio' or
    // 'difference'), as in a country_contrast_chart() or a country_contrast_heatmap()
    // in charts.R, which compares each measure of its contrast by its own method (so
    // the chart redraws itself when that changes). The slider is only shown comparing
    // with the base year, and the radio buttons of the
    // method with either comparison (at once too, as the browser may have restored
    // their choices when reloading the page). Whenever the base year or what the
    // chart shows changes, this hides the tooltip of `chart` (see hideTip()), and
    // calls `redraw`, which reads what it shows from the functions returned
    comparison: function(chart, data, years, redraw, methodOf) {
      function control(id) { return id ? document.getElementById(id) : null; }
      var slider = control(data.baseId);
      var mode = control(data.modeId), method = control(data.methodId);
      // The years that the slider offers, and the base year
      var offered = years || [data.year], year = data.year;

      // What the values are compared with: the base year ('relative') or the
      // previous year ('previous'), or nothing (null) while they're shown as they are
      function against() {
        if (!slider) return null;
        var chosen = mode ? kiadas.checked(mode) : 'relative';
        return chosen === 'relative' || chosen === 'previous' ? chosen : null;
      }

      // Whether they're compared by their differences, rather than their ratios
      function difference() {
        if (!against()) return false;
        return (methodOf ? methodOf() : method && kiadas.checked(method)) === 'difference';
      }

      function showControls() {
        slider.parentElement.hidden = against() !== 'relative';
        if (method) method.parentElement.hidden = !against();
      }

      // Takes the year at the slider as the base year (see kiadas.chosenYear())
      function choose() {
        year = kiadas.chosenYear(slider, offered);
      }

      if (slider) {
        slider.addEventListener('input', function() {
          var before = year;
          choose();
          if (year === before) return;
          kiadas.hideTip(chart);
          redraw();
        });
      }
      if (mode) {
        showControls();
        mode.addEventListener('change', function() {
          kiadas.hideTip(chart);
          showControls();
          redraw();
        });
      }
      if (method) {
        method.addEventListener('change', function() {
          kiadas.hideTip(chart);
          redraw();
        });
      }

      return {
        // What the chart shows, as showView() tells it: null for the values
        // themselves, else what they're compared with ('relative' or 'previous'),
        // with 'Difference' appended for their differences
        display: function() {
          var compared = against();
          return compared && compared + (difference() ? 'Difference' : '');
        },
        // The base year while the values are compared with it, else null
        baseYear: function() {
          return against() === 'relative' ? year : null;
        },
        // Offers the years `years` (in ascending order) on the slider, at the base
        // year or, if it isn't among them, at the nearest one. If there are none,
        // the slider keeps the years it offers. (Without a slider, nothing)
        offer: function(years) {
          if (!slider) return;
          if (years.length) offered = years;
          kiadas.offerYears(slider, offered, year);
          choose();
        },
        // While the values are compared, a function that compares `value`, a value
        // in the year `y`, with the value in the year it's compared with, the base
        // year or the year before `y`, which it gets from the function `valueIn` of
        // the year: divided by it (null if that isn't positive) or, for their
        // differences, less it (null if that's missing; see kiadas.difference());
        // null if `value` is missing. Null while the values are shown as they are
        comparer: function() {
          var compared = against(), less = difference();
          if (!compared) return null;
          return function(y, value, valueIn) {
            if (value == null) return null;
            var reference = valueIn(compared === 'previous' ? String(y - 1) : year);
            if (less) return reference != null ? kiadas.difference(value, reference) : null;
            return reference > 0 ? value / reference : null;
          };
        }
      };
    },
    // The value of the checked radio button of the fieldset `fieldset`, or null if
    // none is checked
    checked: function(fieldset) {
      var input = fieldset.querySelector('input:checked');
      return input ? input.value : null;
    },
    // The position among the years `offered` (in ascending order) of `year` or, if
    // it isn't among them, of the nearest one (of two as near, the earlier one)
    nearestYear: function(offered, year) {
      var at = 0;
      offered.forEach(function(y, i) {
        if (Math.abs(y - year) < Math.abs(offered[at] - year)) at = i;
      });
      return at;
    },
    // Has the slider of a year `slider` (see year_slider() and comparison_filters()
    // in charts.R) offer the years `offered` (in ascending order), whose position its
    // value is, at `year` or, if it isn't among them, at the nearest one
    offerYears: function(slider, offered, year) {
      slider.max = offered.length - 1;
      slider.value = kiadas.nearestYear(offered, year);
    },
    // The positions among the years `offered` (in ascending order) of the two years
    // `years` of a pair of sliders (as those of a year_waterfall_chart() in charts.R):
    // of each, or if it isn't among them, of the nearest one (see nearestYear()). But
    // two different years that would so end up at the same position are kept apart,
    // in the same order: the first moves on to the next position on its side of the
    // second (as the year compared with, from the year examined to the one before it),
    // or if there's none, the second to the next one on the other side (unless only
    // one year is offered)
    pairPositions: function(offered, years) {
      var at = years.map(function(year) { return kiadas.nearestYear(offered, year); });
      var first = Number(years[0]), second = Number(years[1]);
      if (at[0] === at[1] && first !== second && offered.length > 1) {
        var side = first < second ? -1 : 1, next = at[0] + side;
        if (next >= 0 && next < offered.length) at[0] = next;
        else at[1] -= side;
      }
      return at;
    },
    // The year of `offered` that the slider of a year `slider` is at (see
    // offerYears()), which this shows beside the slider, gives to screen readers as
    // its value, and keeps in its data-year attribute, for the title (see
    // add_chart_layout() in charts.R)
    chosenYear: function(slider, offered) {
      var year = offered[slider.value];
      document.getElementById(slider.id + '_value').textContent = year;
      slider.setAttribute('aria-valuetext', year);
      slider.dataset.year = year;
      return year;
    },
    // The format of the numbers of the page (as in the tooltips), in Hungarian: with
    // at most `digits` decimals, or two significant digits if that's more precise,
    // so that small values aren't rounded to 0, and with `signed`, with their sign
    // (but for 0). Each made once, as making one takes longer than using it
    numberFormat: function(digits, signed) {
      var key = digits + (signed ? '+' : '');
      formats[key] = formats[key] || new Intl.NumberFormat('hu-HU', {
        maximumFractionDigits: digits, maximumSignificantDigits: 2,
        roundingPriority: 'morePrecision', signDisplay: signed ? 'exceptZero' : 'auto'
      });
      return formats[key];
    },
    // The lines of `text` broken at its spaces into as few as keep each at most
    // `width` wide, as `measure` (a function of a line) measures them (a word wider
    // than that alone on a line), but also at its line breaks ('\n'), which it keeps:
    // so they make the same text joined by spaces, but for its line breaks. For the
    // titles of the charts and the names of the axes of the heatmaps, which ECharts
    // could break into lines too, but wouldn't tell into how many, which decides how
    // much room they need (see kiadas.chartLayout() in js/layout.js)
    wrapLines: function(text, width, measure) {
      return [].concat.apply([], text.split('\n').map(function(line) {
        return line.split(' ').reduce(function(lines, word) {
          var last = lines[lines.length - 1];
          if (last != null && measure(last + ' ' + word) <= width) {
            lines[lines.length - 1] = last + ' ' + word;
          } else {
            lines.push(word);
          }
          return lines;
        }, []);
      }));
    },
    // Hides the tooltip and the axis pointer of `chart`, and ends any highlighting
    // of its points, as the mouse leaving the chart does. Called whenever its
    // controls change what it shows, before it changes: on touch screens, nothing
    // leaves the chart, so the tooltip of the point last tapped would stay, showing
    // what was there before, and so would the highlighting (which ECharts even keeps
    // on the points it reuses for the new data, if the axis pointer is shown)
    hideTip: function(chart) {
      chart.dispatchAction({ type: 'hideTip' });
      chart.dispatchAction({ type: 'updateAxisPointer', currTrigger: 'leave' });
      chart.dispatchAction({ type: 'downplay' });
    },
    // The size of the symbols of the series of the negative parts of a stack (see
    // add_category_lines() in charts.R): 4 where the part is below 0, else 0 (as at
    // the zeros around it). `value` is the point's row of data
    negativeSymbolSize: function(value, params) {
      return value[params.dimensionNames[params.encode.y[0]]] < 0 ? 4 : 0;
    },
    // The data with the id `id`: those loaded from their file (see load()), or else
    // those in the element of JSON with that id (see json_element() in charts.R),
    // which several charts or filters may share, parsed when first needed, and then
    // kept for the others
    json: function(id) {
      if (id in provided) return provided[id];
      parsed[id] = parsed[id] || JSON.parse(document.getElementById(id).textContent);
      return parsed[id];
    },
    // The labels of a value axis, in Hungarian, with all their decimals:
    // toLocaleString keeps only 3 by default, too few for the ticks of the smallest
    // categories
    axisNumber: function(value) {
      return value.toLocaleString('hu-HU', { maximumFractionDigits: 20 });
    },
    // The formatter of the labels of an axis of categories that sets the label of
    // the category `name` (none if it's null) in the rich text style `highlight` of
    // the labels (see highlight_axis_label() in charts.R), and the others as they are
    highlightLabel: function(name) {
      return function(value) { return value === name ? '{highlight|' + value + '}' : value; };
    },
    // The end of the y axis of stacked parts of a whole of 100% (see add_part_lines()
    // in charts.R): 100 if the top is above it by less than 0.5% of the axis (from
    // rounding errors, or from negative parts too small to see), else ECharts' own
    // (null)
    stackMax: function(value) {
      var range = value.max - Math.min(value.min, 0);
      return value.max > 100 && value.max - 100 < 0.005 * range ? 100 : null;
    },
    // The start of the y axis of stacked parts (see add_part_lines() in charts.R), or
    // of the bars of a country_grouped_chart(): 0 if the bottom is below it by less
    // than 0.5% of the axis (from negative values too small to see), else ECharts'
    // own (null)
    stackMin: function(value) {
      return value.min < 0 && -value.min < 0.005 * (value.max - value.min) ? 0 : null;
    },
    // The end of the y axis of percentages of a whole (see percent_axis_max() in
    // charts.R): 100 if ECharts' own end would be beyond it while no value is, else
    // ECharts' own (null). A value above 100 is left to ECharts, unless the values
    // are `stacked`, when the end is as stackMax() makes it
    percentAxisMax: function(stacked) {
      return function(value) {
        // ECharts' own end, for the values shown: a value axis includes 0, and its
        // step is a fifth of its range, rounded by ECharts' nice() to 1, 2, 3 or 5
        // times a power of 10
        var lo = Math.min(value.min, 0), hi = Math.max(value.max, 0);
        if (value.max > 100) return stacked ? kiadas.stackMax(value) : null;
        var step = echarts.number.nice((hi - lo) / 5, true);
        return Math.ceil(Number((hi / step).toPrecision(12))) * step > 100 ? 100 : null;
      };
    },
    // The end `end` ('min' or 'max') of a value axis that reaches 1 (see markOne()):
    // 1 if the values are all beyond it on that side (all above 1, for 'min', or all
    // below it, for 'max'), else ECharts' own (null), as also without values
    reachOne: function(end) {
      return function(value) {
        var v = value[end];
        if (!isFinite(v)) return null;
        return (end === 'min' ? v > 1 : v < 1) ? 1 : null;
      };
    },
    // The ticks of a log axis of ratios from `min` to `max` (as of a
    // country_waterfall_chart() in charts.R): round ratios, as evenly spaced on the
    // axis as round numbers can be, and nearly symmetric around 1, so that a ratio and
    // its inverse are about as far from it. Three in each doubling, 1, 1.25 and 1.5
    // times a power of 2, and their inverses (to two significant digits, as 0.8 and
    // 0.67, but the powers of 2 themselves exactly), if at most `count` (by default 9)
    // of those are needed, or else the powers of 2 alone: from the last of them at or
    // below the smaller of `min` and 1 to the first at or above the larger of `max` and
    // 1 (with one more on either side of 1, if those are both 1), as their `values`, of
    // which the first and the last end the axis (`min` and `max`). Null if even the
    // powers of 2 would be too many, for ECharts' own ticks
    ratioTicks: function(min, max, count) {
      var lo = Math.min(min, 1), hi = Math.max(max, 1);
      if (!(lo > 0 && hi < Infinity)) return null;
      // Up to the power of 2 beyond the first one at or beyond both ends
      var top = Math.ceil(Math.log2(Math.max(hi, 1 / lo))) + 1;
      var ladders = [[1, 1.25, 1.5], [1]];
      for (var l = 0; l < ladders.length; l++) {
        var values = [1];
        for (var j = 0; j <= top; j++) {
          ladders[l].forEach(function(m) {
            var v = m * Math.pow(2, j);
            if (v > 1) values.push(v, m === 1 ? 1 / v : Number((1 / v).toPrecision(2)));
          });
        }
        values.sort(function(a, b) { return a - b; });
        var first = -1, last = -1;
        values.forEach(function(v, i) {
          if (v <= lo) first = i;
          if (v >= hi && last < 0) last = i;
        });
        if (first === last) {
          first--;
          last++;
        }
        var shown = values.slice(first, last + 1);
        if (shown.length <= (count || 9)) {
          return { min: shown[0], max: shown[shown.length - 1], values: shown };
        }
      }
      return null;
    },
    // Marks off 1 on a chart of lines over the years that may show ratios, with the
    // series of the id 'one' after its lines (see one_line_series in charts.R), by
    // merging into `option`, the options of a call of setOption(), which it returns:
    // while the lines are ratios (with `one`), the y axis reaches 1 (see
    // reachOne()), which the line of the series marks off, in `lineStyle`, that of
    // the line of the x axis, which is hidden then, as it would mark off 0 or the
    // bottom of the plot instead (its ticks are hidden anyway, by ECharts' default);
    // else there's no line of 1, the x axis marks off 0 itself (as the axis of the
    // values and of their differences includes 0), and the y axis has its own ends:
    // ECharts', or the end that `option` gives it (as yAxis.max)
    markOne: function(option, one, lineStyle) {
      var xAxis = option.xAxis = option.xAxis || {};
      var yAxis = option.yAxis = option.yAxis || {};
      xAxis.axisLine = { show: !one };
      yAxis.min = one ? kiadas.reachOne('min') : null;
      if (one || !('max' in yAxis)) yAxis.max = one ? kiadas.reachOne('max') : null;
      option.series = (option.series || []).concat({
        id: 'one', markLine: { data: one ? [{ yAxis: 1 }] : [], lineStyle: lineStyle }
      });
      return option;
    },
    // The formatter of a tooltip of values (for ECharts' tooltip.formatter), made
    // from `cfg` (see line_tooltip() in charts.R): a title, then a line for each
    // point hovered (or for the item hovered) with a value, with its marker, its
    // name and, in bold, its value, with at most cfg.digits decimals (see
    // numberFormat()), followed by cfg.unit. The points without a value (null here,
    // NA in R, as in the plan for the years without a deflator) are left out, as
    // Number() would show them as 0, and there's no tooltip if none has one. The
    // value, the title (of the first point) and the names are the properties of a
    // point at the paths cfg.value, cfg.title and cfg.label (as 'value.1', the
    // second element of its data, or 'value.country', a field of its data row). By
    // default, a point's name is its 'name' (as for the title) and its 'seriesName',
    // and its value is that of the column its series plots: from a dataset, the
    // data of a point is its whole row as an object, not [x, y]. The formatter keeps
    // `cfg` (as its property cfg), so that modeTooltip() can make the same with
    // another unit and decimals. With `rename`, a function of a name and its point,
    // the title and the names are what it makes of them (as of a group of countries:
    // see groupName()), which the formatter also keeps (as its property rename)
    lineTooltip: function(cfg, rename) {
      var format = kiadas.numberFormat(cfg.digits);
      function at(p, path) {
        return path.split('.').reduce(function(o, key) { return o[key]; }, p);
      }
      function value(p) {
        return cfg.value ? at(p, cfg.value) : p.value[p.dimensionNames[p.encode.y[0]]];
      }
      function named(text, p) { return rename ? rename(text, p) : text; }
      var formatter = function(params) {
        params = [].concat(params).filter(function(p) { return value(p) != null; });
        if (!params.length) return '';
        return named(at(params[0], cfg.title || 'name'), params[0]) + '<br>' +
          params.map(function(p) {
            return p.marker + ' ' + named(at(p, cfg.label || 'seriesName'), p) +
              ': <b style="white-space: nowrap">' + format.format(Number(value(p))) +
              cfg.unit + '</b>';
          }).join('<br>');
      };
      formatter.cfg = cfg;
      formatter.rename = rename;
      return formatter;
    },
    // The name `name` of a country or, if `groups` has it, of a group of countries,
    // then followed by how many of its members have a value in `values` (those of
    // the countries of the data in a year, by their positions), of which its value
    // there is the average, out of how many members it has: `groups` has, by the
    // name of each group, the `positions` of its members among the countries of the
    // data (of those with any data), and its `size` (see country_data() in charts.R).
    // As "EU27 (26/27 ország)". With `earlier` (unless it's undefined), the values of
    // the year that the value is compared with (null if there are none), called
    // `when` (as "a bázisévben"), also how many of its members have a value there,
    // unless as many
    groupName: function(name, groups, values, earlier, when) {
      var group = groups && groups[name];
      if (!group) return name;
      function count(v) {
        return v ? group.positions.filter(function(i) { return v[i] != null; }).length : 0;
      }
      var n = count(values);
      var text = name + ' (' + n + '/' + group.size + ' ország';
      if (earlier !== undefined && count(earlier) !== n) {
        text += ', ' + when + ' ' + count(earlier);
      }
      return text + ')';
    },
    // The formatter of the tooltip of a chart that switches between the values and
    // comparing them, from `format`, that of the values (made by lineTooltip()):
    // while the data as they are for what the chart shows, current() (see
    // modeData()), have a unit and decimals of their own (`unit` and `digits`, as
    // those of the values compared), the same formatter with those (each made
    // once), else `format` itself
    modeTooltip: function(format, current) {
      var formatters = {};
      return function(params) {
        var d = current();
        if (d.digits == null) return format(params);
        var key = d.digits + '|' + d.unit;
        formatters[key] = formatters[key] || kiadas.lineTooltip(
          Object.assign({}, format.cfg, { digits: d.digits, unit: d.unit }), format.rename
        );
        return formatters[key](params);
      };
    },
    // The lines of the tooltip of a category's planned and actual spending in a
    // year, in a plan_actual_chart() or a plan_actual_heatmap(): the `marker` of its
    // point or cell, the `name` of the category and the `year`, then the `plan` and
    // the `actual` value, named by `labels`, followed by `unit`, with at most
    // `digits` decimals (see numberFormat()), and the deviation from the plan, in
    // the same unit (in percentage points between percentages) and, unless there's
    // no plan to compare with (a plan of 0), relative to the plan
    planActualTooltip: function(marker, name, year, plan, actual, labels, unit, digits) {
      function number(value, signed) {
        return kiadas.numberFormat(digits, signed).format(Number(value));
      }
      function bold(text) { return '<b style="white-space: nowrap">' + text + '</b>'; }
      var deviation = number(actual - plan, true) + (unit === '%' ? ' százalékpont' : unit);
      if (plan) {
        deviation += ' (' + (100 * (actual / plan - 1)).toLocaleString('hu-HU', {
          maximumFractionDigits: 1, signDisplay: 'exceptZero'
        }) + '%)';
      }
      return [
        marker + ' ' + name + ', ' + year,
        labels[0] + ': ' + bold(number(plan) + unit),
        labels[1] + ': ' + bold(number(actual) + unit),
        'Eltérés a tervtől: ' + bold(deviation)
      ];
    },
    // The colour scale of the heatmap `chart` (of add_category_heatmap() or
    // add_country_heatmap()): a function that draws it with the ticks it's given
    // (from the bottom up, at their positions as fractions of the height of the
    // bar), in the font and the colour of the labels of the axes, as a bar of the
    // colours scale.stops (from the bottom up) or, if it's also given `stops`, of
    // those (as a heatmap may switch between colourings), scale.height px tall,
    // with the ticks and their labels on its right, the labels at the ends within
    // its height, so that it lines up with the plot. It's drawn at first beside the
    // plot, 12px from it, from its top (where add_chart_layout() then puts it), and
    // then over itself: as there are always 5 ticks, ECharts updates its elements
    // one by one (it would mix up the old and the new ones, if the group were
    // replaced). With `lazy`, it's drawn with ECharts' lazyUpdate (see onFilter())
    colorScale: function(chart, scale) {
      var option = chart.getOption(), label = option.yAxis[0].axisLabel;
      var font = { fill: label.color, fontSize: label.fontSize,
        fontFamily: option.textStyle.fontFamily };
      var context = document.createElement('canvas').getContext('2d');
      context.font = font.fontSize + 'px ' + font.fontFamily;
      var drawn = false;
      return function(ticks, lazy, stops) {
        var labelWidth = Math.max.apply(null, ticks.map(function(tick) {
          return context.measureText(tick.label).width;
        }));
        var children = [{
          type: 'rect', shape: { width: 12, height: scale.height }, silent: true,
          style: {
            fill: { type: 'linear', x: 0, y: 1, x2: 0, y2: 0,
                    colorStops: stops || scale.stops }
          }
        }];
        ticks.forEach(function(tick, i) {
          var y = Math.round(scale.height * (1 - tick.position));
          children.push({
            // A pixel high, within the height of the bar. (Not a line, whose bounds
            // ECharts would widen, moving the bar below the top of the plot)
            type: 'rect', silent: true, style: { fill: label.color },
            shape: { x: 12, y: Math.min(y, scale.height - 1), width: 4, height: 1 }
          }, {
            type: 'text', x: 19, y: y, silent: true,
            style: Object.assign({
              text: tick.label,
              verticalAlign: i === 0 ? 'bottom' : i === ticks.length - 1 ? 'top' : 'middle'
            }, font)
          });
        });
        var group = { id: 'colorScale', children: children };
        if (!drawn) {
          Object.assign(group, { type: 'group', right: 10, top: option.grid[0].top });
        }
        drawn = true;
        chart.setOption({
          graphic: { elements: [group] },
          grid: { right: 10 + 19 + Math.ceil(labelWidth) + 12 }
        }, { lazyUpdate: !!lazy });
      };
    },
    // The colouring of the cells of a heatmap by their values `values` (see
    // add_country_heatmap() in charts.R, which describes it, and
    // add_category_heatmap() with `sequential = TRUE`), in `colors`, those of the
    // middles of its pieces, from the smallest values to the largest, with the ticks
    // no further than `max` (unless it's null): the pieces of its visualMap, and the
    // ticks of its colour scale (see colorScale()). Without values, as if they were
    // all 0
    sequentialColoring: function(values, colors, max) {
      // `value` without the error of floating-point arithmetic (as in 3 * 0.1)
      function round(value) { return Number(value.toPrecision(12)); }

      // The least of 1, 1.5, 2, 2.5, 3, 4, 5, 6 and 8 times a power of 10 that is at
      // least `value` (a positive number)
      function niceStep(value) {
        var power = Math.pow(10, Math.floor(Math.log10(value)));
        return [1, 1.5, 2, 2.5, 3, 4, 5, 6, 8, 10]
          .map(function(m) { return round(m * power); })
          .find(function(step) { return step >= value; });
      }

      // The quantile `p` of the sorted `values`, interpolated between the two values
      // around it, as R's quantile() does by default
      function quantile(values, p) {
        var h = (values.length - 1) * p, i = Math.floor(h);
        return i + 1 < values.length ? values[i] + (h - i) * (values[i + 1] - values[i]) :
          values[i];
      }

      values = values.slice().sort(function(a, b) { return a - b; });
      if (!values.length) values = [0];
      var lo = quantile(values, 0.05), hi = quantile(values, 0.95);
      // The largest tick there may be, if any, cuts off the range
      if (max != null) {
        lo = Math.min(lo, max);
        hi = Math.min(hi, max);
      }
      var step, start;
      // The ticks by the step `s`, from its multiple at or below `lo`, and low
      // enough for the last of them to be at or below `max`
      function spread(s) {
        step = s;
        var from = max == null ? lo : Math.min(lo, max - 4 * step);
        start = round(Math.floor(round(from / step)) * step);
      }
      // If all the values are the same, a step of a quarter of their size, or of 1
      // if they're all 0
      spread(niceStep((hi - lo) / 4 || Math.abs(hi) / 4 || 1));
      // A larger step, while the ticks would end below `hi`. If even a step of
      // `max` doesn't do, the ticks may go beyond it, as larger steps would end
      // them at 0 at most. (With a `max` of 100, a step of 25 does for any values
      // within 0 and 100, so only values far below 0 could need that)
      while (round(start + 4 * step) < hi) {
        if (max != null && step >= max) max = null;
        spread(niceStep(1.01 * step));
      }
      // The bound between the pieces i and i + 1, halfway between their middles,
      // which run from `start` to the last tick
      var n = colors.length;
      function bound(i) { return start + 4 * step * (i + 0.5) / (n - 1); }
      return {
        pieces: colors.map(function(color, i) {
          var piece = { color: color };
          if (i > 0) piece.gte = bound(i - 1);
          if (i < n - 1) piece.lt = bound(i);
          return piece;
        }),
        ticks: [0, 1, 2, 3, 4].map(function(i) {
          var text = round(start + i * step).toLocaleString('hu-HU', {
            maximumFractionDigits: 20
          });
          return { position: i / 4,
                   label: i === 0 ? '\u2264 ' + text : i === 4 ? '\u2265 ' + text : text };
        })
      };
    },
    // The colouring of the cells of a heatmap by comparisons of the values, `values`
    // (see add_category_heatmap() and add_country_heatmap() in charts.R), in
    // `colors`, those of the middles of its pieces, from the largest decrease to the
    // largest increase (see diverging_colors there): the ratios on the log scale of
    // `ratioScale`, from 1/max to max, labelled at its ticks (see ratio_scale()
    // there) or, with `linear`, the differences on a linear scale from -M to M, where
    // M is the 90th percentile of their absolute values, rounded up to 1, 2 or 5
    // times a power of 10 (or 1 if they're all 0), so that a few large values don't
    // leave the others barely tinted (the values beyond take the colours at the
    // ends): the pieces of its visualMap, and the ticks of its colour scale (see
    // colorScale())
    divergingColoring: function(values, colors, ratioScale, linear) {
      var range = 1, ticks = ratioScale.ticks;
      if (linear) {
        var sizes = values.map(Math.abs).sort(function(a, b) { return a - b; });
        var q = sizes.length ? sizes[Math.floor(0.9 * (sizes.length - 1))] : 0;
        if (q > 0) {
          var power = Math.pow(10, Math.floor(Math.log10(q)));
          range = [1, 2, 5, 10].map(function(s) { return s * power; })
            .find(function(s) { return s >= q; });
        }
        ticks = [-1, -0.5, 0, 0.5, 1].map(function(t, i) {
          var text = (range * t).toLocaleString('hu-HU', { maximumFractionDigits: 20 });
          return { position: (t + 1) / 2,
                   label: i === 0 ? '\u2264 ' + text : i === 4 ? '\u2265 ' + text : text };
        });
      }
      // The bound between the pieces i and i + 1, halfway between their middles,
      // which run from -1 to 1
      var n = colors.length;
      function bound(i) {
        var position = -1 + 2 * (i + 0.5) / (n - 1);
        return linear ? range * position : Math.pow(ratioScale.max, position);
      }
      return {
        pieces: colors.map(function(color, i) {
          var piece = { color: color };
          if (i > 0) piece.gte = bound(i - 1);
          if (i < n - 1) piece.lt = bound(i);
          return piece;
        }),
        ticks: ticks
      };
    }
  };
})();

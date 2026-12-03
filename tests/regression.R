# Regression test of the page kiadas.qmd: renders it as it is in a git commit
# (`baseline`, by default the last one) and as it is in the working tree, each into
# a folder of its own (leaving docs/ alone), and compares the two. First their HTML:
# the data of each chart (but for its options whose values are JavaScript code),
# the data of its render hooks, and the page around the charts (but for its
# scripts). This is for information only, as refactoring may well change the code.
# Then, decisively, how they work, each in a headless Chrome or Edge of its own (via
# chromote), the two at once, neither loading anything from the internet: whether
# every chart is drawn for printing the page as it's loaded, whether each chart is
# drawn as it comes near while the page is scrolled through, and not before, the
# charts drawn, what their tooltips show as the mouse hovers them, the state of every
# chart (its options, what it shows, the image it draws, its description for screen
# readers, the extent and the labels of its axes, and its data file in CSV) and of
# every control at first and after each step of a series of interactions (every
# dropdown in turn, and every combination of the radio buttons and the ends of the
# sliders of each chart, then the first and the last item of each legend, switched
# and back, then hovering one), each once the charts have settled, and the files of
# every download menu, before and after the interactions; then, on a phone, whose
# narrow screen has the page lay the charts out otherwise, the state of every chart
# and control at first, after every dropdown in turn, and with the phone turned
# sideways and back, and the files of every download menu. With `strict = FALSE`, the
# options may differ, as long as all the rest is the same. If the charts don't settle
# in time after a step (see `wait`), the test can't tell. See tests/README.md. Run it
# from the folder of the project:
#
#   source("tests/regression.R"); regression_test()
#
# or, as a command, which exits with status 1 unless the two work the same, and 2 if
# it can't tell (with --loose, as with `strict = FALSE`):
#
#   Rscript tests/regression.R [baseline] [--loose]

regression_test <- local({

  # The files of the commit `ref` in the folder `dir`, without what the page doesn't
  # need: the rendered site and the big data files. (Of the commit's tree, as git
  # would add a header of the commit's id, which untar() warns about)
  export_commit <- function(ref, dir) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    tar <- file.path(dir, "project.tar")
    processx::run("git", c("archive", "--format=tar", "-o", tar, paste0(ref, "^{tree}"), "--", ".",
                           ":(exclude)docs",
                           ":(exclude)koltsegvetes-funkcionalis-kiadas.csv",
                           ":(exclude)koltsegvetes-funkcionalis-kiadas.xlsx",
                           ":(exclude)koltsegvetes-funkcionalis-kiadas.zip"))
    utils::untar(tar, exdir = dir, tar = "internal")
    unlink(tar)
    dir
  }

  # Renders `page` of the project in the folder `project` into the folder `out`, and
  # returns the path of the HTML file
  render_page <- function(project, page, out) {
    quarto <- if (requireNamespace("quarto", quietly = TRUE)) quarto::quarto_path()
    if (is.null(quarto) || !nzchar(quarto)) quarto <- Sys.which("quarto")
    if (!nzchar(quarto)) stop("Quarto isn't found")
    dir.create(out, recursive = TRUE, showWarnings = FALSE)
    processx::run(quarto, c("render", page, "--output-dir", normalizePath(out, winslash = "/")),
                  wd = project)
    file.path(out, sub("\\.qmd$", ".html", basename(page)))
  }

  # The HTML files `base` and `new`, compared: for each chart (by the id of its
  # element), whether it's in both, whether its data are the same but for its
  # options whose values are JavaScript code (those htmlwidgets evaluates), how many
  # of those changed, whether the data of its render hooks are the same, and how
  # many of their code changed; and whether the page around the charts is the same
  # but for its scripts (if not, the first line where it differs, and the two lines
  # from a little before where they part)
  compare_html <- function(base, new) {
    read <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    base <- read(base); new <- read(new)
    re <- '<script type="application/json" data-for="([^"]*)">(.*?)</script>'
    widgets <- function(html) {
      m <- regmatches(html, gregexpr(re, html, perl = TRUE))[[1]]
      setNames(lapply(sub(re, "\\2", m, perl = TRUE), jsonlite::fromJSON, simplifyVector = FALSE),
               sub(re, "\\1", m, perl = TRUE))
    }
    # The value at a path of htmlwidgets' evals (as "opts.yAxis.0.max"), or NULL
    key <- function(k) if (grepl("^[0-9]+$", k)) as.integer(k) + 1L else k
    get_at <- function(x, keys) {
      for (k in keys) {
        k <- key(k)
        if (!is.list(x) || (is.integer(k) && k > length(x)) || (is.character(k) && is.null(x[[k]]))) {
          return(NULL)
        }
        x <- x[[k]]
      }
      x
    }
    set_at <- function(x, keys, value) {
      k <- key(keys[1])
      if (length(keys) == 1) x[[k]] <- value else x[[k]] <- set_at(x[[k]], keys[-1], value)
      x
    }
    wb <- widgets(base); wn <- widgets(new)
    rows <- lapply(union(names(wb), names(wn)), function(id) {
      b <- wb[[id]]; n <- wn[[id]]
      if (is.null(b) || is.null(n)) {
        return(data.frame(widget = id, in_both = FALSE, data_same = NA, js_changed = NA,
                          hooks_data_same = NA, hooks_changed = NA))
      }
      xb <- b$x; xn <- n$x; changed <- 0L
      for (p in union(unlist(b$evals), unlist(n$evals))) {
        keys <- strsplit(p, ".", fixed = TRUE)[[1]]
        vb <- get_at(xb, keys); vn <- get_at(xn, keys)
        if (!identical(vb, vn)) changed <- changed + 1L
        if (!is.null(vb)) xb <- set_at(xb, keys, "JS")
        if (!is.null(vn)) xn <- set_at(xn, keys, "JS")
      }
      hb <- b$jsHooks$render; hn <- n$jsHooks$render
      data.frame(
        widget = id, in_both = TRUE,
        data_same = identical(xb, xn) && setequal(unlist(b$evals), unlist(n$evals)),
        js_changed = changed,
        hooks_data_same = identical(lapply(hb, `[[`, "data"), lapply(hn, `[[`, "data")),
        hooks_changed = if (length(hb) == length(hn)) {
          sum(!mapply(function(x, y) identical(x$code, y$code), hb, hn))
        } else NA
      )
    })
    strip <- function(html) {
      html <- gsub(re, "", html, perl = TRUE)
      html <- gsub('<script src="site_libs/kiadas-[^"]*"( defer="")?></script>\\s*', "", html,
                   perl = TRUE)
      strsplit(gsub("(?s)<script>(?:(?!</script>).)*</script>\\s*", "", html, perl = TRUE), "\n")[[1]]
    }
    rb <- strip(base); rn <- strip(new)
    difference <- if (!identical(rb, rn)) {
      n <- min(length(rb), length(rn))
      line <- which(rb[seq_len(n)] != rn[seq_len(n)])[1]
      if (is.na(line)) line <- n + 1L
      lb <- strsplit(if (line <= length(rb)) rb[line] else "", "")[[1]]
      ln <- strsplit(if (line <= length(rn)) rn[line] else "", "")[[1]]
      m <- min(length(lb), length(ln))
      at <- which(lb[seq_len(m)] != ln[seq_len(m)])[1]
      if (is.na(at)) at <- m + 1L
      around <- function(chars) paste(chars[max(1, at - 40):min(length(chars), at + 60)], collapse = "")
      list(line = line, baseline = around(lb), working = around(ln))
    }
    list(widgets = do.call(rbind, rows), rest_same = identical(rb, rn), rest_difference = difference)
  }

  # Run before any script of the page: collects the resources it couldn't load and the
  # errors and warnings it writes to the console (its exceptions are collected through
  # the DevTools protocol: see browser_run()), keeps the files it saves (the links
  # clicked to download them) instead of saving them, and watches which charts come
  # near the window (see scrollThrough() in js_helpers). The errors leave out the folder
  # of the page, which differs between the two versions, so that the same error reads
  # the same in both, and the resources from the internet, which aren't loaded (see
  # browser_run()), read as blocked. (In a function, so that its variables don't mix
  # with those of the page)
  js_inject <- r"-(
    (function() {
      window.__errors = [];
      var folder = location.href.replace(/[?#].*$/, '').replace(/[^\/]*$/, '');
      function report(text) {
        window.__errors.push(String(text).split(folder).join(''));
      }
      window.addEventListener('error', function(e) {
        var t = e.target, url = t && t !== window && (t.src || t.href);
        if (url) report((/^https?:/.test(url) ? 'blocked: ' : 'resource: ') + url);
      }, true);
      ['error', 'warn'].forEach(function(level) {
        var f = console[level];
        console[level] = function() {
          report('console.' + level + ': ' + Array.from(arguments).join(' '));
          return f.apply(console, arguments);
        };
      });
      window.__blobs = {};
      var create = URL.createObjectURL;
      URL.createObjectURL = function(b) {
        var u = create.call(URL, b);
        window.__blobs[u] = b;
        return u;
      };
      window.__saved = [];
      var click = HTMLElement.prototype.click;
      HTMLAnchorElement.prototype.click = function() {
        if (this.download) {
          window.__saved.push({ name: this.download, href: this.href });
          return;
        }
        return click.call(this);
      };
      // The charts that have come within a window's height of the window, as the page
      // only draws each once it has (see kiadas.defer() in js/kiadas.js), by the ids of
      // their elements: each watched from when it's added to the page, so from the
      // first time the page itself could see where it is
      window.__near = new Set();
      var near = new IntersectionObserver(function(entries) {
        entries.forEach(function(e) { if (e.isIntersecting) window.__near.add(e.target.id); });
      }, { rootMargin: '100% 0px' });
      new MutationObserver(function(records) {
        records.forEach(function(r) {
          r.addedNodes.forEach(function(node) {
            if (node.nodeType !== 1) return;
            if (node.matches('.html-widget')) near.observe(node);
            node.querySelectorAll('.html-widget').forEach(function(el) { near.observe(el); });
          });
        });
      }).observe(document, { childList: true, subtree: true });
    })();
  )-"

  # The functions of the test in the page
  js_helpers <- r"-(
    const sleep = ms => new Promise(resolve => setTimeout(resolve, ms));
    // A 32-bit FNV-1a hash of a string or of bytes, in hexadecimal
    function fnv(s) {
      let h = 0x811c9dc5;
      for (let i = 0; i < s.length; i++) {
        h ^= typeof s === 'string' ? s.charCodeAt(i) : s[i];
        h = Math.imul(h, 0x01000193) >>> 0;
      }
      return h.toString(16);
    }
    const widgets = () => Array.from(document.querySelectorAll('.html-widget'));
    const pending = () => document.querySelectorAll('.kiadas-deferred').length +
      widgets().filter(el => !echarts.getInstanceByDom(el)).length;

    // The times of the last 'rendered' and 'finished' events of each chart, kept by
    // the page, as each call of the test defines these functions anew
    window.__renders = window.__renders || new Map();
    // Waits until the charts have settled after a step: until each of them has
    // finished since it last rendered (its animations are over, and its description
    // for screen readers is updated, as add_chart_description() in charts.R does it
    // then), and none of them has rendered for 100 ms (as one may only start to
    // render a frame or two after the step, as with a lazy update), but at most `max`
    // ms. Returns whether they settled, and if they didn't, records `what` they were
    // to settle after (see collectFiles())
    async function settle(max, what) {
      widgets().forEach(el => {
        const chart = echarts.getInstanceByDom(el);
        if (!chart || window.__renders.has(chart)) return;
        const times = { rendered: 0, finished: 0 };
        window.__renders.set(chart, times);
        chart.on('rendered', () => { times.rendered = performance.now(); });
        chart.on('finished', () => { times.finished = performance.now(); });
      });
      const start = performance.now();
      await new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve)));
      for (;;) {
        const now = performance.now();
        let last = 0, busy = false;
        window.__renders.forEach((times, chart) => {
          last = Math.max(last, times.rendered);
          if (times.finished < times.rendered || !chart.getZr().animation.isFinished()) {
            busy = true;
          }
        });
        if (!busy && now - last >= 100) return true;
        if (now - start >= max) {
          (window.__unsettled = window.__unsettled || []).push(what);
          return false;
        }
        await sleep(20);
      }
    }

    // Draws every chart, as before printing, and once they have settled (see
    // settle(), which waits at most `wait` ms), returns their ids (`ids`), and the
    // charts still not drawn after 30 s (`undrawn`), each by its id and what the page
    // says in its place instead, if anything (as that its data couldn't be loaded)
    async function renderAll(wait) {
      window.dispatchEvent(new Event('beforeprint'));
      for (let i = 0; i < 60 && pending(); i++) await sleep(500);
      await settle(wait, 'rendering the charts');
      const undrawn = widgets().filter(el => !echarts.getInstanceByDom(el)).map(el => {
        const note = el.querySelector('.kiadas-note');
        return note ? el.id + ' ("' + note.textContent + '")' : el.id;
      });
      return { ids: widgets().map(el => el.id), undrawn: undrawn };
    }

    // Scrolls through the page from its top, half a window at a time, as a reader
    // would, before anything else draws the charts (see renderAll()), and returns the
    // charts that the page drew before they had come within a window's height of the
    // window (`early`), as it should only draw each once it has (see js_inject, which
    // watches which have), and those it hadn't drawn 10 s after they came into the
    // window (`late`). At each stop, it waits until the charts in the window have been
    // drawn (their data may have to be loaded first), and the charts have settled (see
    // settle(), which waits at most `wait` ms)
    async function scrollThrough(wait) {
      const height = window.innerHeight, early = new Set(), late = new Set();
      const drawn = el => !!echarts.getInstanceByDom(el);
      const inWindow = () => widgets().filter(el => {
        const r = el.getBoundingClientRect();
        return r.bottom > 0 && r.top < height && !late.has(el.id);
      });
      // Down to the end of the page, which grows as the charts are drawn
      for (let y = 0; y < 1e6; y += height / 2) {
        window.scrollTo({ top: y, behavior: 'instant' });
        for (let i = 0; i < 20 && inWindow().some(el => !drawn(el)); i++) await sleep(500);
        await settle(wait, 'scrolling the page to ' + Math.round(window.scrollY));
        inWindow().forEach(el => { if (!drawn(el)) late.add(el.id); });
        widgets().forEach(el => {
          if (drawn(el) && !window.__near.has(el.id)) early.add(el.id);
        });
        if (window.scrollY + height >= document.documentElement.scrollHeight - 1) break;
      }
      return { early: Array.from(early), late: Array.from(late) };
    }

    // The axes of a chart: their extent, and the labels their formatters make of
    // their ticks
    function axesOf(chart) {
      const out = [];
      ['xAxis', 'yAxis'].forEach(type => {
        chart.getModel().eachComponent(type, model => {
          const axis = model.axis;
          if (!axis) { out.push(type + ':none'); return; }
          try {
            const fmt = model.get(['axisLabel', 'formatter']);
            const ticks = axis.scale.getTicks().map(t => t.value);
            const labels = typeof fmt === 'function' ? ticks.map((v, i) =>
              fmt(axis.type === 'category' ? axis.scale.getLabel({ value: v }) : v, i)) : [];
            out.push(type + ':' + axis.scale.getExtent().join('/') + ':' + labels.join('|'));
          } catch (e) {
            out.push(type + ':ERR ' + e.message);
          }
        });
      });
      return out.join(';');
    }

    // What a chart shows, read from ECharts' model rather than from its options, so
    // that it doesn't depend on how the options are organised (as into datasets, or
    // into series kept empty for later): of each series shown (not switched off in
    // the legend) with any items, its name, type and colours, and of each of its
    // items, its name, its values on the axes (or that its colour shows), from its
    // row of data if that's an object (from a dataset), else as ECharts parsed them,
    // and its own colours; the items of each legend, and whether they're switched
    // on; the titles; the pieces of each visualMap; and the size of the chart
    function contentOf(chart) {
      const model = chart.getModel();
      const series = [], legends = [], titles = [], maps = [];
      model.eachSeries(s => {
        const data = s.getData();
        if (!data.count()) return;
        const dims = ['x', 'y', 'value'].map(d => data.mapDimension(d)).filter(Boolean);
        const style = data.getVisual('style') || {};
        const items = [];
        for (let i = 0; i < data.count(); i++) {
          const raw = data.getRawDataItem(i);
          const values = dims.map(d => {
            if (raw && raw.constructor === Object && d in raw) return raw[d];
            const info = data.getDimensionInfo(d), v = data.get(d, i);
            return info && info.ordinalMeta ? info.ordinalMeta.categories[v] : v;
          });
          const own = data.getItemVisual(i, 'style') || {};
          items.push([data.getName(i)].concat(values, [own.fill, own.stroke]));
        }
        series.push({ name: s.name, type: s.subType, fill: style.fill, stroke: style.stroke,
                      items: items });
      });
      model.eachComponent('legend', legend => {
        legends.push(legend.getData().map(item => {
          const name = item.get('name');
          return [name, legend.isSelected(name)];
        }));
      });
      model.eachComponent('title', title => titles.push(title.get('text')));
      model.eachComponent('visualMap', map => {
        maps.push([map.get('dimension'), map.get('pieces')]);
      });
      return JSON.stringify({ series: series, legends: legends, titles: titles, maps: maps,
                              size: [chart.getWidth(), chart.getHeight()] });
    }

    // The data file (CSV) of the chart `el` as it is now: the hashes of its name and of
    // its bytes, saved through the chart's download menu as clickDownloads() saves it,
    // but not kept, and without leaving the page scrolled to the menu, which focuses
    // its button ('none' if the chart has no menu)
    async function csvOf(el) {
      const menu = el.parentElement && el.parentElement.querySelector('.dropdown[id$="_download"]');
      const item = menu && menu.querySelector('[data-format="csv"]');
      if (!item) return 'none';
      const from = window.__saved.length, top = window.scrollY;
      item.click();
      window.scrollTo({ top: top, behavior: 'instant' });
      const saved = window.__saved.splice(from);
      const blob = saved.length === 1 && window.__blobs[saved[0].href];
      if (!blob) return 'none';
      delete window.__blobs[saved[0].href];
      return fnv(saved[0].name) + fnv(new Uint8Array(await blob.arrayBuffer()));
    }

    // The state of the page: for each chart, its options, what it shows (see
    // contentOf()), the image it draws, its description for screen readers, its axes
    // and its data file (see csvOf()); the state of every control; and the years shown
    // beside the sliders
    async function snapshot() {
      const charts = [];
      for (const el of widgets()) {
        const c = echarts.getInstanceByDom(el);
        charts.push(c ? [fnv(JSON.stringify(c.getOption())), fnv(contentOf(c)),
                         fnv(c.getDataURL({ type: 'png', pixelRatio: 1 })),
                         fnv(el.getAttribute('aria-label') || ''), fnv(axesOf(c)),
                         await csvOf(el)].join(':') :
          'none:none:none:none:none:none');
      }
      const controls = Array.from(document.querySelectorAll('select, input')).map(e => {
        const opts = e.tagName === 'SELECT' ? Array.from(e.options).map(o => o.value).join('|') : '';
        return e.id + '=' + (e.type === 'radio' ? e.checked : e.value) +
          (e.hidden || e.closest('[hidden]') ? ':h' : '') + '[' + fnv(opts) + ']' +
          (e.dataset.year ? '@' + e.dataset.year : '');
      }).join(';');
      const shown = Array.from(document.querySelectorAll('[id$="_value"]')).map(s => s.textContent);
      return charts.join(',') + '#' + fnv(controls) + '#' + shown.join('|');
    }

    // Clicks every item of every download menu
    function clickDownloads() {
      document.querySelectorAll('.dropdown[id$="_download"]').forEach(menu => {
        ['png', 'jpg', 'svg', 'xlsx', 'csv'].forEach(f => {
          menu.querySelector('[data-format="' + f + '"]').click();
        });
      });
    }

    // Where the mouse hovers the item `i` of the series `s` of `chart`, in the chart's
    // own coordinates (null if the item isn't drawn): its point on a line (of a stacked
    // area, just inside the area, from its edge), or the middle of its bar, cell or
    // symbol
    function itemPosition(chart, s, i) {
      const data = s.getData();
      if (s.subType === 'line') {
        const points = data.getLayout('points');
        const x = points && points[2 * i], y = points && points[2 * i + 1];
        if (!isFinite(x) || !isFinite(y)) return null;
        const over = data.getCalculationInfo('stackedOverDimension');
        if (!over || !s.get('areaStyle')) return [x, y];
        const base = chart.convertToPixel({ seriesIndex: s.seriesIndex },
          [data.get(data.mapDimension('x'), i), data.get(over, i)]);
        const d = base[1] - y;
        return isFinite(d) ? [x, y + Math.sign(d) * Math.min(2, Math.abs(d) / 2)] : [x, y];
      }
      const el = data.getItemGraphicEl(i);
      if (!el) return null;
      const rect = el.getBoundingRect().clone(), m = el.getComputedTransform();
      if (m) rect.applyTransform(m);
      const x = rect.x + rect.width / 2, y = rect.y + rect.height / 2;
      return isFinite(x) && isFinite(y) ? [x, y] : null;
    }

    // The points of `chart` that the mouse hovers to see its tooltips: the first, the
    // middle and the last of the items drawn of each of its first two series shown
    // (not switched off in the legend) that react to the mouse (see itemPosition())
    function hoverTargets(chart) {
      const targets = [];
      let series = 0;
      chart.getModel().eachSeries(s => {
        if (series === 2 || s.get('silent')) return;
        const positions = [];
        for (let i = 0; i < s.getData().count(); i++) {
          const p = itemPosition(chart, s, i);
          if (p) positions.push(p);
        }
        if (!positions.length) return;
        series++;
        new Set([0, Math.floor((positions.length - 1) / 2), positions.length - 1])
          .forEach(j => targets.push(positions[j]));
      });
      return targets;
    }

    // Hovering the charts with the mouse, as a user would: browser_run() moves the
    // mouse between these calls, so that the charts' own handlers of the mouse run
    // too (as those of the lines of parts, whose tooltips only show the line under
    // the mouse). startTips(k) has the tooltip formatter of the k-th chart record what
    // it returns, and returns at how many points the chart will be hovered (see
    // hoverTargets()), or null if it has no formatter; aimTip(k, t) scrolls the t-th
    // of those to the middle of the window, and returns where it is in the window;
    // readTip() waits until the formatter has returned something and then nothing
    // more for 100 ms (or for 500 ms if it returns nothing, as where no tooltip
    // shows), and returns the last thing it returned (or null); endTips(k), once the
    // mouse has left the chart, hides its tooltip and its axis pointer at once (as the
    // mouse leaving does after a delay), and restores its formatter
    function startTips(k) {
      const chart = echarts.getInstanceByDom(widgets()[k]);
      const original = ((chart.getOption().tooltip || [])[0] || {}).formatter;
      if (typeof original !== 'function') return null;
      const tip = window.__tip = { original: original, out: [], from: 0 };
      chart.setOption({ tooltip: { formatter: function() {
        const r = original.apply(this, arguments);
        tip.out.push(r);
        return r;
      } } });
      tip.targets = hoverTargets(chart);
      return tip.targets.length;
    }
    function aimTip(k, t) {
      const el = widgets()[k], target = window.__tip.targets[t];
      window.scrollTo({ top: window.scrollY + el.getBoundingClientRect().top + target[1] -
                             window.innerHeight / 2, behavior: 'instant' });
      const rect = el.getBoundingClientRect();
      window.__tip.from = window.__tip.out.length;
      return [rect.left + target[0], rect.top + target[1]];
    }
    async function readTip() {
      const tip = window.__tip, start = performance.now();
      let count = tip.out.length, since = start;
      for (;;) {
        await sleep(20);
        const now = performance.now();
        if (tip.out.length !== count) { count = tip.out.length; since = now; }
        if (count > tip.from ? now - since >= 100 : now - start >= 500) break;
      }
      return count > tip.from ? tip.out[count - 1] : null;
    }
    async function endTips(k) {
      const chart = echarts.getInstanceByDom(widgets()[k]);
      chart.dispatchAction({ type: 'hideTip' });
      chart.dispatchAction({ type: 'updateAxisPointer', currTrigger: 'leave' });
      await sleep(100);
      chart.setOption({ tooltip: { formatter: window.__tip.original } });
      window.__tip = null;
    }

    // Fires the events of the user changing the dropdown or the slider `c`, as the
    // browser does once a choice is picked or the slider is let go: input, then
    // change, both bubbling
    function changed(c) {
      c.dispatchEvent(new Event('input', { bubbles: true }));
      c.dispatchEvent(new Event('change', { bubbles: true }));
    }

    // The choice that the dropdown `select` is turned to: its last one, but for those
    // that the dropdowns before it in its cell have (so that two dropdowns of the same
    // choices, as the two countries of a country_waterfall_chart(), differ), or null if
    // that's its choice already
    function lastChoice(select) {
      const cell = select.closest('.cell');
      const before = cell ? Array.from(cell.querySelectorAll('select.form-select'))
        .filter(s => s.compareDocumentPosition(select) & Node.DOCUMENT_POSITION_FOLLOWING)
        .map(s => s.value) : [];
      const choices = Array.from(select.options, o => o.value).filter(v => !before.includes(v));
      const last = choices[choices.length - 1];
      return last === undefined || last === select.value ? null : last;
    }

    // Changes every control in turn, in their order on the page, each in the state
    // that the controls before it left, as the user would (see changed()): a dropdown
    // to its last choice (see lastChoice()), and the groups of radio buttons and the
    // sliders of a chart (those in the cell of the page that has it), together, at the
    // last of them, to every combination of their choices (see combine()). Then it
    // switches the first and the last item of each chart's first legend with several,
    // and back, then highlights the second item of each chart's first legend with more
    // than two, as hovering it would, and returns the state of the page at first and
    // after each step, once the charts have settled (see settle(), which waits at most
    // `wait` ms)
    async function interact(wait) {
      await settle(wait, 'initial');
      const steps = [{ step: 'initial', state: await snapshot() }];
      async function step(name) {
        await settle(wait, name);
        steps.push({ step: name, state: await snapshot() });
      }
      const shown = el => !el.hidden && !el.closest('[hidden]');
      // The buttons shown of the group of radio buttons `group`
      const radios = group => Array.from(group.querySelectorAll('input[type=radio]')).filter(shown);
      const isSlider = group => group.type === 'range';
      // The current choice of the group of radio buttons or the slider `group`: the
      // value of its button checked, or the year it's at
      const valueOf = group => isSlider(group) ? group.dataset.year || group.value :
        (group.querySelector('input[type=radio]:checked') || {}).value;
      // The choices of the group of radio buttons or the slider `group` other than its
      // current one, looked up anew each time, as the groups before it may change them
      // (which buttons are shown, or the buttons themselves, as filter_radio_dependent()
      // in charts.R fills its group in again, or the years of a slider): the values of
      // the buttons shown, or the two ends of the slider, if it's shown (as the slider
      // of the base year is only shown comparing with the base year)
      function alternatives(group) {
        if (!isSlider(group)) return radios(group).filter(r => !r.checked).map(r => r.value);
        if (!shown(group) || Number(group.max) <= 0) return [];
        return ['0', group.max].filter(v => v !== group.value);
      }
      // Makes `value` the choice of `group`, as the user would, unless it's no longer
      // offered: returns whether it did
      function pick(group, value) {
        if (!alternatives(group).includes(value)) return false;
        if (isSlider(group)) {
          group.value = value;
          changed(group);
        } else {
          radios(group).find(r => r.value === value).click();
        }
        return true;
      }
      // Visits every combination of the choices of the groups of radio buttons and
      // the sliders `groups`, from the one at `j` on, depth first: those of the groups
      // after it with its current choice, then with each of its other choices, in
      // turn, so that each change gives a new combination (as the choices offered
      // depend only on the groups before). Each step is named after the group changed
      // and its new choice, and the choices then of all the groups
      async function combine(groups, j) {
        if (j === groups.length) return;
        await combine(groups, j + 1);
        for (const value of alternatives(groups[j])) {
          if (!pick(groups[j], value)) continue;
          await step((isSlider(groups[j]) ? 'input#' : 'fieldset#') + groups[j].id + '=' +
                     valueOf(groups[j]) + ' [' + groups.map(valueOf).join(' | ') + ']');
          await combine(groups, j + 1);
        }
      }
      const controls = document.querySelectorAll('select.form-select, fieldset, input[type=range]');
      for (const c of controls) {
        if (c.tagName === 'SELECT') {
          const choice = lastChoice(c);
          if (choice === null) continue;
          c.value = choice;
          changed(c);
          await step('select#' + c.id);
        } else {
          const cell = c.closest('.cell');
          const groups = cell ? Array.from(cell.querySelectorAll('fieldset, input[type=range]')) : [c];
          if (c === groups[groups.length - 1]) await combine(groups, 0);
        }
      }
      // The first and the last item of the legend, then back, in the reverse order, so
      // that the chart is as it was, unless the page has switched one back itself (as a
      // heatmap does, whose names in the legend aren't of series to hide)
      for (const el of widgets()) {
        const chart = echarts.getInstanceByDom(el);
        const legends = chart.getOption().legend || [];
        const index = legends.findIndex(l => (l.data || []).length > 1);
        if (index < 0) continue;
        const names = legends[index].data.map(d => typeof d === 'string' ? d : d.name);
        const selected = name => chart.getModel().getComponent('legend', index).isSelected(name);
        const switched = [];
        for (const name of [names[0], names[names.length - 1]]) {
          const before = selected(name);
          chart.dispatchAction({ type: 'legendToggleSelect', name: name });
          await step(el.id + ' legend: ' + name);
          if (selected(name) !== before) switched.push(name);
        }
        for (const name of switched.reverse()) {
          chart.dispatchAction({ type: 'legendToggleSelect', name: name });
          await step(el.id + ' legend back: ' + name);
        }
      }
      for (const el of widgets()) {
        const chart = echarts.getInstanceByDom(el);
        const legend = (chart.getOption().legend || []).find(l => (l.data || []).length > 2);
        if (!legend) continue;
        const name = typeof legend.data[1] === 'string' ? legend.data[1] : legend.data[1].name;
        chart.dispatchAction({ type: 'highlight', seriesName: name });
        await step(el.id + ' highlight: ' + name);
        chart.dispatchAction({ type: 'downplay', seriesName: name });
        await settle(wait, el.id + ' downplay: ' + name);
      }
      return steps;
    }

    // The page on a phone (see browser_run(), which sets up its tab as one): its state
    // once its charts are drawn as before printing (see renderAll()), and after each
    // dropdown is turned to its last choice, in turn, as interact() turns them, so that
    // the charts are laid out anew for other names in their titles and legends, which a
    // phone's narrow screen may have to cut short (or no longer), each once the charts
    // have settled (see settle(), which waits at most `wait` ms); and the files of every
    // download menu at first (see clickDownloads())
    async function onPhone(wait) {
      await renderAll(wait);
      const steps = [{ step: 'at first', state: await snapshot() }];
      clickDownloads();
      for (const c of document.querySelectorAll('select.form-select')) {
        const choice = lastChoice(c);
        if (choice === null) continue;
        c.value = choice;
        changed(c);
        await settle(wait, 'select#' + c.id);
        steps.push({ step: 'select#' + c.id, state: await snapshot() });
      }
      return steps;
    }

    // The files saved so far, each by its name, type, size and hash, and what the
    // charts didn't settle after in time (see settle())
    async function collectFiles() {
      const files = [];
      for (const s of window.__saved) {
        const file = { name: s.name };
        if (s.href.startsWith('blob:')) {
          const blob = window.__blobs[s.href];
          file.type = blob.type;
          file.size = blob.size;
          file.hash = /\.(csv|svg)$/.test(s.name) ? fnv(await blob.text()) :
            fnv(new Uint8Array(await blob.arrayBuffer()));
        } else {
          file.type = s.href.slice(5, s.href.indexOf(';'));
          file.size = s.href.length;
          file.hash = fnv(s.href);
        }
        files.push(file);
      }
      return { files: files, unsettled: window.__unsettled || [] };
    }
  )-"

  # An exception of the page, from its details as the DevTools protocol reports them
  # (see browser_run()), as the page's own 'error' events would describe it: "error: "
  # and its message, after "Uncaught" (or "Uncaught (in promise)" for a promise
  # rejected with nothing to handle it), then, if it was thrown in a file, where: the
  # file's URL and the line. (Of an exception thrown in a file of the page, which the
  # page may not see into, the protocol gives the message in place of "Uncaught")
  describe_exception <- function(d) {
    text <- if (is.null(d$text)) "" else d$text
    if (is.list(d$exception)) {
      # Of an error, the first line of its description (the rest is its stack), else
      # the value thrown
      value <- if (!is.null(d$exception$description)) {
        sub("\n.*", "", d$exception$description)
      } else if (!is.null(d$exception$value)) as.character(d$exception$value)
      if (length(value) && !endsWith(text, value)) text <- paste(text, value)
    }
    paste0("error: ", text,
           if (!is.null(d$url) && nzchar(d$url)) paste0(" @", d$url, ":", d$lineNumber + 1))
  }

  # A new tab of the browser `chrome`, of the size `width` x `height`, with the HTML
  # file `html` opened in it, loading nothing from the internet (as StatCounter's
  # counter): so that the two pages load the same whatever the network
  # does (each resource blocked is an error of the page, the same in both), and the
  # test isn't counted as a visit of the site. `setup`, if any, a function of the tab,
  # sets it up further before the page is opened
  open_page <- function(chrome, html, width, height, setup = NULL) {
    tab <- chromote::ChromoteSession$new(parent = chrome, width = width, height = height)
    tab$Network$enable()
    tab$Network$setBlockedURLs(urls = list("http://*", "https://*"))
    if (!is.null(setup)) setup(tab)
    loaded <- tab$Page$loadEventFired(wait_ = FALSE)
    url <- normalizePath(html, winslash = "/")
    tab$Page$navigate(paste0("file://", if (!startsWith(url, "/")) "/", url), wait_ = FALSE)
    tab$wait_for(loaded)
    Sys.sleep(1)
    tab
  }

  # Runs the JavaScript `js` in the page of the tab `tab`, with the functions of
  # js_helpers, and returns what it returns (JSON), parsed (with `simplify` as
  # jsonlite's simplifyVector). Within an hour, as the interactions alone take
  # several minutes
  run_js <- function(tab, js, simplify = TRUE) {
    res <- tab$Runtime$evaluate(paste0("(async () => {", js_helpers, "\n", js, "\n})()"),
                                awaitPromise = TRUE, returnByValue = TRUE, timeout_ = 3600)
    if (!is.null(res$exceptionDetails)) {
      stop("JavaScript error: ", res$exceptionDetails$exception$description)
    }
    jsonlite::fromJSON(res$result$value, simplifyVector = simplify)
  }

  # The size of a phone's screen in CSS pixels, held upright (as an iPhone 12 to 15's),
  # for the page on a phone (see browser_run())
  phone_size <- c(390L, 844L)

  # Opens the HTML file `html` in a browser of its own: first in a tab of the size
  # `width` x `height` only to check the print path (see below), then in another of that
  # size to scroll through it, draw its charts (stopping if any of them isn't drawn),
  # and record what the test compares, and last in one of a phone's size (see
  # phone_size), waiting at most `wait` ms for the charts to settle after each step
  # (see settle() in js_helpers)
  browser_run <- function(html, wait, width = 1280, height = 1000) {
    chrome <- chromote::Chromote$new()
    on.exit(chrome$close(), add = TRUE)
    wait <- as.integer(wait)
    # The print path: the page as it's loaded, without scrolling, drawn as before
    # printing (see renderAll() in js_helpers), which should draw every chart. The
    # charts it doesn't draw even in 30 s, with what the page says in their place
    tab <- open_page(chrome, html, width, height)
    unprinted <- as.character(unlist(run_js(tab, sprintf(
      "return JSON.stringify(await renderAll(%d));", wait))$undrawn))
    tab$close()
    # Then the rest, in tabs that collect the exceptions of the page, through the
    # DevTools protocol (see describe_exception()), as of those thrown in its files the
    # page itself only learns "Script error.": opened from the disk, they count as of
    # another origin. Those of each tab under its name in `exceptions`
    exceptions <- list()
    watch <- function(tab, name) {
      exceptions[[name]] <<- character()
      tab$Runtime$enable()
      tab$Runtime$exceptionThrown(callback_ = function(e) {
        exceptions[[name]] <<- c(exceptions[[name]], describe_exception(e$exceptionDetails))
      })
      tab$Page$addScriptToEvaluateOnNewDocument(source = js_inject)
    }
    b <- open_page(chrome, html, width, height, setup = function(tab) watch(tab, "main"))
    on.exit(b$close(), add = TRUE, after = FALSE)
    evaluate <- function(js, simplify = TRUE) run_js(b, js, simplify)
    # The errors so far of the page in the tab `tab`, whose exceptions are under `name`
    # (see watch()): those it collected itself (see js_inject), then its exceptions,
    # whose URLs leave out its folder, as js_inject leaves it out of the others
    folder <- sub("[^/]*$", "", sub("[?#].*$", "", evaluate("return JSON.stringify(location.href);")))
    errors_of <- function(tab, name) {
      c(as.character(unlist(run_js(tab, "return JSON.stringify(window.__errors);"))),
        gsub(folder, "", exceptions[[name]], fixed = TRUE))
    }
    page_errors <- function() errors_of(b, "main")
    # What the tooltips of the charts show as the mouse hovers their points, one chart
    # after the other (see startTips() in js_helpers): for each chart, what each point
    # shows (NULL if nothing), or NULL if the chart has no formatter of its tooltips.
    # The mouse then rests in the top left corner of the window, off the charts
    capture_tooltips <- function() {
      n <- evaluate("return JSON.stringify(widgets().length);")
      lapply(seq_len(n) - 1L, function(k) {
        count <- evaluate(sprintf("return JSON.stringify(startTips(%d));", k))
        if (is.null(count)) return(NULL)
        tips <- lapply(seq_len(count) - 1L, function(t) {
          at <- evaluate(sprintf("return JSON.stringify(aimTip(%d, %d));", k, t))
          b$Input$dispatchMouseEvent(type = "mouseMoved", x = at[[1]], y = at[[2]])
          evaluate("return JSON.stringify(await readTip());", simplify = FALSE)
        })
        b$Input$dispatchMouseEvent(type = "mouseMoved", x = 1, y = 1)
        evaluate(sprintf("await endTips(%d); return 'null';", k))
        tips
      })
    }
    # First the page is scrolled through, as a reader would, before anything else draws
    # its charts (see scrollThrough() in js_helpers)
    lazy <- evaluate(sprintf("return JSON.stringify(await scrollThrough(%d));", wait))
    lazy <- lapply(lazy[c("early", "late")], function(ids) as.character(unlist(ids)))
    rendered <- evaluate(sprintf("return JSON.stringify(await renderAll(%d));", wait))
    # A chart that isn't drawn can neither be tried nor compared: stops at once, saying
    # which and why, rather than at the first step that uses it, with an obscure error
    undrawn <- as.character(unlist(rendered$undrawn))
    if (length(undrawn)) {
      errors <- page_errors()
      stop("In ", html, ", these charts weren't drawn within 30 s, so they can't be ",
           "compared:\n", paste0("  ", undrawn, collapse = "\n"),
           "\nThe errors of the page:\n",
           if (length(errors)) paste0("  ", errors, collapse = "\n") else "  none",
           call. = FALSE)
    }
    ids <- rendered$ids
    tips_before <- capture_tooltips()
    evaluate("clickDownloads(); return 'null';")
    steps <- evaluate(sprintf("return JSON.stringify(await interact(%d));", wait))
    tips_after <- capture_tooltips()
    evaluate("clickDownloads(); await sleep(2000); return 'null';")
    files <- evaluate("return JSON.stringify(await collectFiles());")
    errors <- page_errors()
    # Last, the page on a phone (see onPhone() in js_helpers), in a tab of a phone's size
    # and pixel ratio, held upright, then turned sideways and back, which has the page
    # lay the charts out anew. Its steps, its files, its errors (but for those of the
    # page above) and what the charts didn't settle after go with the others, after
    # "on a phone: "
    on_phone <- function(x) paste("on a phone:", x, recycle0 = TRUE)
    turn <- function(tab, size) {
      tab$Emulation$setDeviceMetricsOverride(width = size[1], height = size[2],
                                             deviceScaleFactor = 3, mobile = TRUE)
    }
    phone <- open_page(chrome, html, phone_size[1], phone_size[2], setup = function(tab) {
      turn(tab, phone_size)
      watch(tab, "phone")
    })
    phone_steps <- run_js(phone, sprintf("return JSON.stringify(await onPhone(%d));", wait))
    for (k in c("turned sideways", "turned back")) {
      turn(phone, if (k == "turned sideways") rev(phone_size) else phone_size)
      name <- jsonlite::toJSON(k, auto_unbox = TRUE)
      phone_steps <- rbind(phone_steps, run_js(phone, sprintf(paste(
        "await sleep(300); await settle(%d, %s);",
        "return JSON.stringify([{ step: %s, state: await snapshot() }]);"), wait, name, name)))
    }
    phone_files <- run_js(phone, "await sleep(2000); return JSON.stringify(await collectFiles());")
    phone_errors <- setdiff(errors_of(phone, "phone"), errors)
    phone$close()
    phone_steps$step <- on_phone(phone_steps$step)
    if (NROW(phone_files$files)) phone_files$files$name <- on_phone(phone_files$files$name)
    list(ids = ids, unprinted = unprinted, lazy = lazy, tips_before = tips_before,
         tips_after = tips_after, steps = rbind(steps, phone_steps),
         files = rbind(files$files, phone_files$files), errors = c(errors, on_phone(phone_errors)),
         unsettled = c(as.character(unlist(files$unsettled)),
                       on_phone(as.character(unlist(phone_files$unsettled)))))
  }

  # The parts of the state of a chart in a snapshot (see snapshot() in js_helpers)
  chart_parts <- c("options", "content", "image", "description", "axes", "data file")

  # The states `states` (from browser_run()) without the options of the charts, which
  # refactoring may organise differently without changing what the charts show
  without_options <- function(states) {
    vapply(states, function(state) {
      p <- strsplit(state, "#", fixed = TRUE)[[1]]
      charts <- strsplit(p[1], ",", fixed = TRUE)[[1]]
      p[1] <- paste(sub("^[^:]*", "-", charts), collapse = ",")
      paste(p, collapse = "#")
    }, "", USE.NAMES = FALSE)
  }

  # The steps after which the states `base` and `new` differ (from browser_run()), and
  # what differs then: which parts of which charts (by the ids of their elements in
  # `ids`), the controls, or the years shown. A data frame of the step and what
  # differs, separated by commas; if the steps themselves differ, only the first one
  differences <- function(base, new, ids) {
    n <- min(nrow(base), nrow(new))
    i <- which(base$step[seq_len(n)] != new$step[seq_len(n)])[1]
    if (!is.na(i)) {
      return(data.frame(step = base$step[i], what = paste("the step itself:", new$step[i])))
    }
    parts <- function(state) {
      p <- strsplit(state, "#", fixed = TRUE)[[1]]
      charts <- strsplit(p[1], ",", fixed = TRUE)[[1]]
      by_chart <- unlist(lapply(seq_along(charts), function(k) {
        setNames(strsplit(charts[k], ":", fixed = TRUE)[[1]], paste(ids[k], chart_parts))
      }))
      c(by_chart, controls = p[2], `years shown` = if (length(p) > 2) p[3] else "")
    }
    rows <- lapply(which(base$state[seq_len(n)] != new$state[seq_len(n)]), function(i) {
      a <- parts(base$state[i]); b <- parts(new$state[i])
      keys <- union(names(a), names(b))
      what <- keys[is.na(a[keys]) | is.na(b[keys]) | a[keys] != b[keys]]
      data.frame(step = base$step[i], what = paste(what, collapse = ", "))
    })
    if (nrow(base) != nrow(new)) {
      rows <- c(rows, list(data.frame(step = "(the end)", what = "the number of steps")))
    }
    do.call(rbind, c(list(data.frame(step = character(), what = character())), rows))
  }

  # The results of browser_run() for the two versions, compared. Whether the options of
  # the charts are the same after each step (`options`) only counts with `strict`.
  # Whether the two work the same is NA (unknown) if the charts didn't settle in time
  # after a step in either, as the states compared may then be incomplete
  compare_runs <- function(base, new, strict) {
    fb <- base$files; fn <- new$files
    same_files <- NROW(fb) == NROW(fn) && NROW(fb) > 0 &&
      all(fb$name == fn$name & fb$type == fn$type & fb$size == fn$size & fb$hash == fn$hash)
    content <- function(steps) data.frame(step = steps$step, state = without_options(steps$state))
    # The errors in any order, as those of asynchronous code may come in another one,
    # and the exceptions without their lines (see describe_exception()), as refactoring
    # may well move the code that throws them (the summary still shows the lines)
    error_set <- function(errors) {
      sort(sub("^(error: .* @[^ ]*):[0-9]+$", "\\1", errors), method = "radix")
    }
    checks <- c(charts = identical(base$ids, new$ids),
                printing = identical(base$unprinted, new$unprinted),
                lazy = identical(base$lazy, new$lazy),
                tooltips_before = identical(base$tips_before, new$tips_before),
                tooltips_after = identical(base$tips_after, new$tips_after),
                interactions = identical(content(base$steps), content(new$steps)),
                options = identical(base$steps, new$steps),
                downloads = same_files,
                errors = identical(error_set(base$errors), error_set(new$errors)))
    decisive <- if (strict) names(checks) else setdiff(names(checks), "options")
    # The charts (by the ids of their elements) whose tooltips differ
    tips <- function(b, n) {
      if (length(b) != length(n)) return("all, as their number differs")
      new$ids[!mapply(identical, b, n)]
    }
    # The steps after which the charts didn't settle in time, in each version
    unsettled <- list(baseline = base$unsettled, working = new$unsettled)
    list(pass = if (any(lengths(unsettled) > 0)) NA else all(checks[decisive]),
         checks = checks, strict = strict,
         charts = length(new$ids), steps = nrow(new$steps),
         distinct_states = length(unique(new$steps$state)), files = NROW(fn),
         differences = if (!checks[["interactions"]]) {
           differences(content(base$steps), content(new$steps), new$ids)
         } else if (!checks[["options"]]) differences(base$steps, new$steps, new$ids),
         tooltips = list(before = tips(base$tips_before, new$tips_before),
                         after = tips(base$tips_after, new$tips_after)),
         # The files that differ (by name), if there are as many of them
         files_different = if (NROW(fb) == NROW(fn)) {
           unique(fn$name[!(fb$name == fn$name & fb$type == fn$type & fb$size == fn$size &
                              fb$hash == fn$hash)])
         },
         unprinted = list(baseline = base$unprinted, working = new$unprinted),
         lazy = list(baseline = base$lazy, working = new$lazy),
         errors = list(baseline = base$errors, working = new$errors),
         unsettled = unsettled)
  }

  print_summary <- function(r, baseline, kept) {
    w <- r$static$widgets
    cat("\nThe working tree against ", baseline, "\n\n", sep = "")
    cat("HTML (for information, as refactoring may change the code):\n")
    cat(sprintf("  charts in both: %d of %d, their data the same in %d\n",
                sum(w$in_both), nrow(w), sum(w$data_same, na.rm = TRUE)))
    cat(sprintf("  options whose JavaScript changed: %d, render hooks whose code changed: %d\n",
                sum(w$js_changed, na.rm = TRUE), sum(w$hooks_changed, na.rm = TRUE)))
    cat(sprintf("  the data of the render hooks the same in %d charts\n",
                sum(w$hooks_data_same, na.rm = TRUE)))
    d <- r$static$rest_difference
    cat("  the page around the charts (but for its scripts):",
        if (r$static$rest_same) "the same\n" else
          paste0("different, first in line ", d$line, ":\n    ", baseline, ":      ...",
                 d$baseline, "...\n    working tree: ...", d$working, "...\n"))
    cat("\nIn a browser:\n")
    labels <- c(charts = "the charts drawn", printing = "the charts drawn for printing",
                lazy = "the charts drawn as the page scrolls",
                tooltips_before = "the tooltips",
                tooltips_after = "the tooltips after the interactions",
                interactions = "the state after each interaction",
                options = "the options of the charts after each",
                downloads = "the downloaded files", errors = "the errors in the browser")
    for (k in names(r$checks)) {
      cat(sprintf("  %-38s %s%s\n", labels[[k]], if (r$checks[[k]]) "the same" else "DIFFERENT",
                  if (k == "options" && !r$strict) " (for information)" else ""))
    }
    cat(sprintf("  (%d charts, %d steps with %d distinct states, %d files downloaded)\n",
                r$charts, r$steps, r$distinct_states, r$files))
    # The charts not drawn for printing, or drawn too early or too late as the page
    # scrolled, in each version
    what <- c(unprinted = "not drawn for printing", early = "drawn before they came near",
              late = "not drawn once in the window")
    for (v in c("baseline", "working")) {
      flagged <- c(list(unprinted = r$unprinted[[v]]), r$lazy[[v]])
      for (k in names(what)) {
        if (length(flagged[[k]])) {
          cat("  the charts ", what[[k]], " in ", if (v == "baseline") baseline else
                "the working tree", ": ", paste(flagged[[k]], collapse = ", "), "\n", sep = "")
        }
      }
    }
    d <- r$differences
    if (NROW(d)) {
      cat(sprintf("  %d steps differ, the first after %s: %s\n", nrow(d), d$step[1], d$what[1]))
    }
    for (k in c("before", "after")) {
      if (length(r$tooltips[[k]])) {
        cat("  the tooltips ", k, " the interactions differ in: ",
            paste(r$tooltips[[k]], collapse = ", "), "\n", sep = "")
      }
    }
    if (length(r$files_different)) {
      cat("  the files that differ:", paste(r$files_different, collapse = "; "), "\n")
    }
    if (length(r$errors$working)) {
      cat("  errors in the working tree's page:", paste(r$errors$working, collapse = "; "), "\n")
    }
    n <- lengths(r$unsettled)
    if (any(n > 0)) {
      cat(sprintf(paste("  steps after which the charts didn't settle in time (see `wait`),",
                        "so their states may be incomplete: %d in the baseline, %d in the",
                        "working tree\n"), n[["baseline"]], n[["working"]]))
      for (k in names(n)[n > 0]) {
        cat(sprintf("    the first in the %s: %s\n",
                    if (k == "baseline") "baseline" else "working tree", r$unsettled[[k]][1]))
      }
    }
    cat("\n", if (is.na(r$pass)) {
      paste("INCONCLUSIVE: the charts didn't always settle in time (try a larger `wait`),",
            "so it can't tell whether the working tree works as ")
    } else if (r$pass) {
      "PASS: the working tree works as "
    } else "FAIL: the working tree doesn't work as ", baseline, " does\n", sep = "")
    if (!is.null(kept)) cat("The rendered pages are in ", kept, "\n", sep = "")
  }

  # The test: see the top of this file. `baseline` may also be the HTML file of the
  # page rendered earlier, with the site_libs folder of its site beside it (as to
  # compare with changes not committed yet). `page` is the page compared, `wait` the
  # longest time waited after each step for the charts to settle (in ms: see settle()
  # in js_helpers), and `out_dir` the folder in which the test makes a new folder of
  # its own for its files, which it deletes at the end unless `keep` is TRUE (that
  # alone, so nothing else in `out_dir` is ever deleted). With `strict = FALSE`, the
  # options of the charts may differ, as long as the charts show the same (as when
  # their data are organised differently): the options are then compared for
  # information only. Returns the results invisibly: `pass`, whether the two work the
  # same in the browser (NA if it can't tell, as the charts didn't settle in time
  # after a step), `checks`, the comparisons that tell it, and the details
  # (`differences`, the steps after which the two differ, and what differs then;
  # `tooltips`, the charts whose tooltips differ; `files_different`; `unprinted`, the
  # charts that each version didn't draw for printing; `lazy`, those that each drew too
  # early or too late as the page was scrolled through (see scrollThrough() in
  # js_helpers); `unsettled`, the steps after which the charts
  # didn't settle in time, in each version; `static`, the
  # comparison of the HTML; and `runs`, what was recorded in each browser)
  function(baseline = "HEAD", page = "kiadas.qmd", wait = 10000, out_dir = tempdir(),
           keep = FALSE, strict = TRUE) {
    if (!file.exists("_quarto.yml") || !file.exists(page)) {
      stop("Run this from the folder of the project, with _quarto.yml and ", page, " in it")
    }
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
    run_dir <- tempfile("kiadas-regression-", tmpdir = normalizePath(out_dir, winslash = "/"))
    if (!dir.create(run_dir)) stop("Can't create the folder ", run_dir)
    if (!keep) on.exit(unlink(run_dir, recursive = TRUE), add = TRUE)

    if (grepl("\\.html?$", baseline, ignore.case = TRUE) && file.exists(baseline)) {
      base_html <- normalizePath(baseline, winslash = "/")
    } else {
      message("Rendering ", page, " as in ", baseline, "...")
      base_html <- render_page(export_commit(baseline, file.path(run_dir, "baseline")), page,
                               file.path(run_dir, "site_baseline"))
    }
    message("Rendering ", page, " as in the working tree...")
    new_html <- render_page(getwd(), page, file.path(run_dir, "site_working"))
    message("Comparing their HTML...")
    static <- compare_html(base_html, new_html)

    message("Comparing how they work, in two browsers at once (a few minutes)...")
    # The baseline in another R process, at the same time as the working tree here:
    # each step waits until the charts have settled, so the two don't hurry each
    # other (see settle() in js_helpers)
    job <- callr::r_bg(function(run, html, wait) run(html, wait),
                       args = list(run = browser_run, html = base_html, wait = wait),
                       stdout = NULL, stderr = NULL, supervise = TRUE)
    on.exit(job$kill(), add = TRUE, after = FALSE)
    new <- browser_run(new_html, wait)
    job$wait()
    base <- job$get_result()

    result <- c(compare_runs(base, new, strict),
                list(static = static, runs = list(baseline = base, working = new)))
    print_summary(result, baseline, if (keep) run_dir)
    invisible(result)
  }
})

if (sys.nframe() == 0L) {
  # The baseline, if given, and --loose, in any order
  args <- commandArgs(trailingOnly = TRUE)
  flags <- startsWith(args, "--")
  if (length(setdiff(args[flags], "--loose")) || sum(!flags) > 1) {
    stop("Usage: Rscript tests/regression.R [baseline] [--loose]", call. = FALSE)
  }
  result <- regression_test(if (any(!flags)) args[!flags] else "HEAD",
                            strict = !"--loose" %in% args)
  # 0 if the two work the same, 1 if they don't, 2 if it can't tell
  quit(status = if (is.na(result$pass)) 2L else if (result$pass) 0L else 1L)
}

function (el, x, spec, korapChartText) {
  var chart = get_e_charts(el.id);
  var text = korapChartText(spec.locale);
  var option = spec.option;
  var horizontal = spec.horizontal;
  var frequencies = spec.frequencySeries;
  // Panels have grids and axes of their own.
  var grids = [].concat(option.grid);

  // Texts
  if (spec.locale.kind === 'dispersion') {
    option.title[0].text = text.dispersionTitle();
    option.xAxis.name = text.shareAxis;
    var reference = option.series[0];
    reference.name = text.corpusTokens;
    if (option.series.slice(1).some(function (s) { return s.name === reference.name; }))
      reference.name += text.reference;
    option.series.forEach(function (s) {
      s.label.formatter = function (p) { return typeof p.value === 'number' ? text.share(p.value) : ''; };
    });
    var remaining = text.remainingName;
    if (remaining) {
      var categories = option.yAxis.data;
      if (categories.slice(0, -1).indexOf(remaining) !== -1) remaining += text.combined;
      categories[categories.length - 1] = remaining;
    }
  }
  var caption = text.caption(), lines = 0, width = chart.getWidth();
  if (caption) {
    lines = Math.ceil(caption.length * 6.2 / Math.max(width - 30, 100));
    option.title[1] = { text: caption, left: 10, bottom: 4,
      textStyle: { fontSize: 11, fontWeight: 'normal', lineHeight: 15, width: Math.max(width - 30, 100), overflow: 'break' } };
  }
  var theirs = Object.assign({}, x.opts);
  // Credits like those of the hc_ plots, see ec_credits(), in a line of their own at the bottom.
  var credits = Object.assign({ show: true, text: 'KorAP R Client Package',
    link: 'https://github.com/KorAP/RKorAPClient/' }, theirs.korapCredits);
  delete theirs.korapCredits;
  var credit = credits.show ? 12 : 0;
  if (option.title[1]) option.title[1].bottom += credit;
  // Room for the caption, the legend above it, a timeline and, where the value axis is below, its title.
  var below = lines ? lines * 15 + 6 : 0;
  if (option.legend.show !== false && option.legend.bottom !== undefined) {
    option.legend.bottom += below + credit;
    below += 30;
  }
  // A slider that was added with e_datazoom() and not placed explicitly
  if (theirs.dataZoom) theirs.dataZoom = [].concat(theirs.dataZoom).map(function (zoom) {
    zoom = Object.assign({ filterMode: 'none' }, zoom);
    if ((zoom.type || 'slider') !== 'slider' || zoom.orient === 'vertical' || zoom.yAxisIndex !== undefined ||
        zoom.bottom !== undefined || zoom.top !== undefined) return zoom;
    zoom = Object.assign({ height: 22 }, zoom, { bottom: below + credit + 10 });
    if (spec.locale.kind === 'year')
      zoom = Object.assign({ labelFormatter: function (v) { return String(new Date(v).getFullYear()); } }, zoom);
    below += zoom.height + 14;
    return zoom;
  });
  // A vertical slider that was not placed explicitly gets its own room right of the plot.
  var aside = 0;
  // Box plot panels have percentage positions and widths, rather than right margins.
  // Keep their sliders and reserved space proportional so they also fit after resizing.
  var panels = grids.every(function (grid) { return typeof grid.width === 'string' && /%$/.test(grid.width); });
  var percent = function (px) { return 100 * px / Math.max(width, 1) + '%'; };
  if (theirs.dataZoom) theirs.dataZoom = theirs.dataZoom.map(function (zoom) {
    if ((zoom.type || 'slider') !== 'slider' || !(zoom.orient === 'vertical' || zoom.yAxisIndex !== undefined) ||
        zoom.left !== undefined || zoom.right !== undefined) return zoom;
    zoom = Object.assign({ width: 22 }, zoom, { right: aside + 10 });
    var sliderWidth = typeof zoom.width === 'string' && /%$/.test(zoom.width) ?
      parseFloat(zoom.width) * width / 100 : Number(zoom.width);
    if (!isFinite(sliderWidth)) sliderWidth = 22;
    aside += sliderWidth + 14;
    if (panels) {
      zoom.width = percent(sliderWidth);
      zoom.right = percent(zoom.right);
    }
    return zoom;
  });
  // The time axis gets a title like the value axis, with room below its labels.
  var yearTitle = spec.locale.kind === 'year' ? 16 : 0;
  if (yearTitle) Object.assign(option.xAxis, { name: text.de ? 'Jahr' : 'Year', nameLocation: 'middle', nameGap: 28 });
  grids.forEach(function (grid) {
    grid.bottom += (below ? below + (horizontal ? 20 : 0) : 0) + yearTitle + credit;
    if (aside && !panels) grid.right += aside;
  });
  if (aside && panels) {
    var available = Math.max(0, 1 - aside / Math.max(width, 1));
    grids.forEach(function (grid) {
      grid.left = parseFloat(grid.left) * available + '%';
      grid.width = parseFloat(grid.width) * available + '%';
    });
    option.title.slice(2).forEach(function (title) { title.left = parseFloat(title.left) * available + '%'; });
  }
  var valueAxisType = horizontal ? 'xAxis' : 'yAxis';
  [].concat(option[valueAxisType]).forEach(function (valueAxis, index) {
    if (String(valueAxis.name).toLowerCase() === 'ipm') valueAxis.name = 'IPM';
    // Rotated and centred along the axis. ECharts 6 moves it beyond the labels.
    if (!horizontal) Object.assign(valueAxis, { nameLocation: 'middle', nameGap: 15, nameMoveOverlap: true });
    valueAxis.axisLabel = { hideOverlap: grids.length > 1, formatter: function (v) {
      // A zoomed axis ends between steps: leave such an end, e.g. 43.71, unlabelled.
      var model = chart.getModel(), scale = model.getComponent(valueAxisType, index).axis.scale;
      if (scale.type === 'interval') {
        // ECharts 6.1 moved the interval into the scale configuration.
        var interval = typeof scale.getInterval === 'function' ? scale.getInterval() :
          (typeof scale.getConfig === 'function' ? scale.getConfig().interval : undefined);
        var extent = scale.getExtent(), step = v / interval;
        if ((v === extent[0] || v === extent[1]) && Math.abs(step - Math.round(step)) > 1e-6) {
          var zoomed = false;
          model.eachComponent('dataZoom', function (zoom) {
            zoom.eachTargetAxis(function (dim, i) {
              if (dim !== valueAxisType[0] || i !== index) return;
              var proxy = zoom.getAxisProxy(dim, i);
              // ECharts 6.1 returns both windows through getWindow().
              var range = proxy && (typeof proxy.getWindow === 'function' ?
                proxy.getWindow().percent : proxy.getDataPercentWindow());
              if (range && (range[0] > 0 || range[1] < 100)) zoomed = true;
            });
          });
          if (zoomed) return '';
        }
      }
      return spec.unit === '%' ? text.percent(v) : text.number(v) + (spec.unit ? ' ' + spec.unit : ''); } };
  });
  if (spec.categories && !horizontal) [].concat(option.xAxis).forEach(function (axis) {
    axis.axisLabel.width = Math.max(40, .8 * width / spec.categories);
  });
  // File name of saved plots, without characters that file systems do not like
  var name = [].concat(theirs.title || {})[0].text || option.title[0].text ||
    option.series.slice(0, frequencies).map(function (s) { return s.name; }).join(' ');
  name = ('KorAP ' + name).replace(/[^\p{L}\p{N}]+/gu, '-').slice(0, 80).replace(/-$/, '');
  // Clearly mark the button in use.
  option.toolbox.emphasis = { iconStyle: { borderColor: '#D55E00', borderWidth: 2.5 } };
  // filterMode: zooming must not remove the intervals nor the lines to points outside
  var tools = {
    saveAsImage: { name: name, title: text.de ? 'Als SVG speichern' : 'Save as SVG' },
    dataZoom: { filterMode: 'none', title: text.de ? { zoom: 'Ausschnitt aufziehen', back: 'Ausschnitt zurücknehmen' } :
      { zoom: 'Zoom into area', back: 'Undo zoom' } },
    restore: { title: text.de ? 'Alles zurücksetzen' : 'Reset all' },
    // Edited data would lose tooltips, links and intervals.
    dataView: { readOnly: true, title: text.de ? 'Daten anzeigen' : 'Show data',
      lang: text.de ? ['Daten', 'Schließen', ''] : ['Data', 'Close', ''] }
  };
  if (spec.locale.kind === 'year') {
    // Leave the regular year ticks in place, without an extra label at an
    // irregular end of the axis. In particular, keep both labels on a one-year
    // interval. A caller can still choose showMaxLabel explicitly.
    var userYearLabels = ([].concat(theirs.xAxis || {})[0] || {}).axisLabel || {};
    option.xAxis.axisLabel.formatter = function (v) {
      var d = new Date(v);
      if (d.getMonth() || d.getDate() > 1) return '';
      if (userYearLabels.showMaxLabel === undefined) {
        var scale = chart.getModel().getComponent('xAxis', 0).axis.scale;
        if (v === scale.getExtent()[1]) {
          var years = scale.getTicks().filter(function (tick) {
            var date = new Date(tick.value);
            return tick.value < v && date.getMonth() === 0 && date.getDate() === 1;
          }).map(function (tick) { return new Date(tick.value).getFullYear(); });
          years = years.filter(function (y, i) { return i === 0 || y !== years[i - 1]; });
          var n = years.length;
          if (n && d.getFullYear() - years[n - 1] !== (n > 1 ? years[n - 1] - years[n - 2] : 1)) return '';
        }
      }
      return String(d.getFullYear());
    };
    tools.dataView.optionToContent = function () {
      var area = document.createElement('textarea');
      area.readOnly = true;
      area.style.cssText = 'box-sizing:border-box;width:100%;height:100%;font:13px monospace;white-space:pre;tab-size:16';
      area.value = text.yearTable(option.series.slice(0, frequencies));
      return area;
    };
  }
  Object.assign(option.toolbox.feature.saveAsImage, tools.saveAsImage);
  if (theirs.toolbox && theirs.toolbox.feature) {
    var feature = {};
    Object.keys(theirs.toolbox.feature).forEach(function (name) {
      // ECharts cannot select curves nor custom series with a brush
      if (name !== 'brush') feature[name] = Object.assign({}, tools[name], theirs.toolbox.feature[name]);
    });
    theirs.toolbox = Object.assign({}, theirs.toolbox, { feature: feature });
  }
  if (option.legend.selector) {
    option.legend.selector[0].title = text.de ? 'Alle' : 'All';
    option.legend.selector[1].title = text.de ? 'Keine' : 'None';
  }

  // Series names are the legend entries, so an interval hides with its values.
  option.tooltip = { trigger: spec.trigger, confine: true, formatter: function (params) {
    var points = [].concat(params).filter(function (p) { return p.data && p.data.korap; });
    if (!points.length) return '';
    if (spec.locale.kind === 'box') return text.boxTooltip(points[0].data.korap, points[0].name, !!points[0].data.webUIRequestUrl);
    var head = spec.trigger === 'axis' ? points[0].data.korap.year : points[0].name;
    return '<b>' + text.escape(head) + '</b><br/>' + points.map(function (p) {
      return (spec.trigger === 'axis' ? p.marker : '') + text.tooltip(p.data.korap, { name: p.seriesName });
    }).join('<br/>');
  } };

  // Whisker on its bar in both orientations, leaving out the hidden groups.
  function whisker(params, api) {
    var low = api.value(1), high = api.value(2);
    if (isNaN(low) || isNaN(high)) return;
    var visible = api.currentSeriesIndices().filter(function (i) { return i < frequencies; });
    var slot = visible.indexOf(params.seriesIndex - frequencies);
    if (slot < 0) return;
    var bar = option.series[params.seriesIndex - frequencies];
    var layout = api.barLayout({ count: visible.length, barGap: bar.barGap, barCategoryGap: bar.barCategoryGap })[slot];
    var category = api.value(0), across = horizontal ? 1 : 0;
    var from = api.coord(horizontal ? [low, category] : [category, low]);
    var to = api.coord(horizontal ? [high, category] : [category, high]);
    from[across] += layout.offsetCenter; to[across] += layout.offsetCenter;
    var half = Math.min(layout.width * .3, 8);
    function line(a, b) {
      return { type: 'line', shape: { x1: a[0], y1: a[1], x2: b[0], y2: b[1] }, style: { stroke: ink, lineWidth: 1.2 } };
    }
    function cap(p) {
      var a = p.slice(), b = p.slice();
      a[across] -= half; b[across] += half;
      return line(a, b);
    }
    return { type: 'group', children: [line(from, to), cap(from), cap(to)] };
  }

  // Box with whiskers and median, or a single value beyond, next to the visible boxes of its category.
  function box(params, api) {
    var panel = Math.floor(params.seriesIndex / frequencies);
    var visible = api.currentSeriesIndices().filter(function (i) { return Math.floor(i / frequencies) === panel; });
    var slot = visible.indexOf(params.seriesIndex);
    if (slot < 0) return;
    var layout = api.barLayout({ count: visible.length, barGap: '25%', barCategoryGap: '35%', barMaxWidth: 48 })[slot];
    var across = horizontal ? 1 : 0;
    function at(i, shift) {
      var p = api.coord(horizontal ? [api.value(i), api.value(0)] : [api.value(0), api.value(i)]);
      p[across] += layout.offsetCenter + shift;
      return p;
    }
    var color = api.visual('color'), half = layout.width / 2;
    if (api.value(6)) {
      var center = at(1, 0);
      return { type: 'circle', shape: { cx: center[0], cy: center[1], r: 2.5 }, style: { fill: color, opacity: .5 } };
    }
    function line(a, b, width) {
      return { type: 'line', shape: { x1: a[0], y1: a[1], x2: b[0], y2: b[1] }, style: { stroke: color, lineWidth: width } };
    }
    var from = at(2, -half), to = at(4, half), shape = {};
    shape.x = Math.min(from[0], to[0]); shape.width = Math.abs(to[0] - from[0]);
    shape.y = Math.min(from[1], to[1]); shape.height = Math.abs(to[1] - from[1]);
    return { type: 'group', children: [
      line(at(1, 0), at(2, 0), 1.5), line(at(4, 0), at(5, 0), 1.5),
      line(at(1, -half / 2), at(1, half / 2), 1.5), line(at(5, -half / 2), at(5, half / 2), 1.5),
      { type: 'rect', shape: shape, style: { fill: color, fillOpacity: .4, stroke: color, lineWidth: 1.5 } },
      line(at(3, -half), at(3, half), 2.5)
    ] };
  }
  option.series.forEach(function (s) { if (s.type === 'custom') s.renderItem = spec.locale.kind === 'box' ? box : whisker; });

  // A theme, whether chosen before or after this function, brings its own palette.
  if (!x.theme) option.color = spec.palette;
  if (theirs.legend && option.legend.selector) {
    // e_legend() keeps the all/none buttons unless they are set explicitly.
    theirs.legend = [].concat(theirs.legend).map(function (l) {
      return Object.assign({ selector: option.legend.selector }, l);
    });
  }
  // Room for a title that was added with e_title()
  var added = theirs.title && [].concat(theirs.title)[0];
  if (added && added.text && !option.title[0].text) grids.concat(option.title.slice(2)).forEach(function (part) { part.top += 34; });
  var ink = '#737373';
  // Added last: the titles before it belong to the plot, its caption and its panels.
  if (credits.show) option.title.push({ text: credits.text, link: credits.link, right: 8, bottom: 2, padding: 0,
    textStyle: { fontSize: 9, fontWeight: 'normal', color: '#999999' } });
  chart.setOption(option, true);
  if (Object.keys(theirs).length) {
    chart.setOption(theirs);
    // ECharts restores the first option only
    chart.on('restore', function () { chart.setOption(theirs); });
  }
  // A period that ends within a year cuts a line and crowds the label of the year
  // at the border: once zooming pauses, move each border to the nearest year.
  if (spec.locale.kind === 'year') {
    var snapping, adjusting = false;
    var yearStart = function (y) {
      var d = new Date(0);
      d.setFullYear(y, 0, 1); d.setHours(0, 0, 0, 0);
      return d.getTime();
    };
    var year = function (v) {
      var y = new Date(v).getFullYear(), a = yearStart(y), b = yearStart(y + 1);
      return v - a < b - v ? a : b;
    };
    var shiftYear = function (v, n) { return yearStart(new Date(v).getFullYear() + n); };
    // Linked sliders, inside zoom and toolbox zoom share the time axis's proxy.
    // Only use a component that targets the time axis alone, not the value axis.
    var timeZoom = function () {
      var found;
      chart.getModel().eachComponent('dataZoom', function (model) {
        if (found) return;
        var time = false, other = false;
        model.eachTargetAxis(function (dim, index) {
          if (dim === 'x' && index === 0) time = true;
          else other = true;
        });
        if (!time || other) return;
        var proxy = model.getAxisProxy('x', 0);
        if (!proxy || proxy.getAxisModel().axis.type !== 'time') return;
        found = { index: model.componentIndex, proxy: proxy, range: model.getValueRange('x', 0).slice() };
      });
      return found;
    };
    var range = function () { var zoom = timeZoom(); return zoom && zoom.range; };
    var previous = range();
    // Observe the actual time range, not the event's source (toolbox events can
    // be batched and several zoom components may be linked to the same axis).
    chart.on('datazoom', function () {
      if (adjusting) return;
      var current = range();
      if (!current || (previous && current[0] === previous[0] && current[1] === previous[1])) return;
      previous = current;
      clearTimeout(snapping);
      snapping = setTimeout(function () {
        if (chart.isDisposed()) return;
        var zoom = timeZoom();
        if (!zoom || !zoom.range.every(Number.isFinite)) return;
        var from = year(zoom.range[0]), to = year(zoom.range[1]);
        // The proxy knows the unzoomed limits and the permitted zoom spans.
        // In particular, a single year or a maxSpan below one year cannot be snapped.
        var bounds = zoom.proxy._extent || zoom.proxy._dataExtent, limits = zoom.proxy.getMinMaxSpan();
        if (bounds) {
          if (from < bounds[0]) from = shiftYear(from, 1);
          if (to > bounds[1]) to = shiftYear(to, -1);
        }
        var feasible = function (a, b) {
          return a < b && (!bounds || (a >= bounds[0] && b <= bounds[1])) &&
            (limits.minValueSpan == null || b - a >= limits.minValueSpan) &&
            (limits.maxValueSpan == null || b - a <= limits.maxValueSpan);
        };
        if (to === from) {
          // At the last year, expand towards the start instead of past the corpus.
          if (feasible(from, shiftYear(from, 1))) to = shiftYear(from, 1);
          else from = shiftYear(to, -1);
        }
        if (!feasible(from, to) || (from === zoom.range[0] && to === zoom.range[1])) return;
        // Even if another constraint changes our requested range, never retry
        // a correction in response to our own action.
        adjusting = true;
        try {
          chart.dispatchAction({ type: 'dataZoom', dataZoomIndex: zoom.index, startValue: from, endValue: to });
        } finally {
          adjusting = false;
          previous = range();
        }
      }, 250);
    });
    chart.on('restore', function () { clearTimeout(snapping); previous = range(); });
  }
  var paper = chart.getOption().backgroundColor;
  var rgb = typeof paper === 'string' ? echarts.color.parse(paper) : null;
  if (rgb && rgb[3] > 0 && (rgb[0] + rgb[1] + rgb[2]) / 3 < 128) {
    ink = '#C8C8C8';
    chart.resize(); // redraw the whiskers
  }

  // Saved images leave out the All and None buttons, which only work on a page.
  // The save button of the toolbox calls getDataURL() too.
  var getDataURL = chart.getDataURL;
  chart.getDataURL = function () {
    var legend = [].concat(chart.getOption().legend || [])[0];
    var buttons = legend && legend.selector;
    if (buttons) chart.setOption({ legend: { selector: false } });
    try {
      return getDataURL.apply(chart, arguments);
    } finally {
      if (buttons) chart.setOption({ legend: { selector: buttons } });
    }
  };

  // ECharts offers "all" and "inverse" buttons only: let the second one mean none.
  chart.on('legendinverseselect', function (e) {
    var shown = Object.keys(e.selected).filter(function (name) { return e.selected[name]; });
    if (shown.length) chart.dispatchAction({ type: 'legendUnSelect', batch: shown.map(function (name) { return { name: name }; }) });
  });
}

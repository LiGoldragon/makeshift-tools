// Build-time only. The page still gives the artifact renderer live Mermaid.

// Build the same plot in display units; keep numeric coordinates proportional.
// The full chart title and category names stay in Mermaid's accessible text.
function compactXY(model, authored, sizes, compact, originalHorizontal) {
  const {xAxis, yAxis, plots, title, accTitle, description} = model;
  const horizontal = originalHorizontal || (xAxis.categories && plots.some(plot => plot.type === 'bar'));
  const font = document.createElement('canvas').getContext('2d');
  const measure = (value, size) => {
    font.font = size + 'px ' + sizes.fontFamily;
    return font.measureText(value).width;
  };
  const shorten = (value, budget, size, suffix = '') => {
    if (measure(value + suffix, size) <= budget) return value + suffix;
    const letters = [...value];
    while (letters.length && measure(letters.join('').trimEnd() + compact.ellipsis + suffix, size) > budget) letters.pop();
    return letters.join('').trimEnd() + compact.ellipsis + suffix;
  };
  const unitFor = value => compact.units.find(unit => Math.abs(value) >= unit.scale);
  const suffixFor = value => {
    const unit = unitFor(value);
    return unit ? Number((value / unit.scale).toFixed(compact.fractionDigits)) + unit.suffix : String(value);
  };
  const range = [yAxis.min, yAxis.max, ...plots.flatMap(plot => plot.data.map(([, value]) => value))];
  const unit = unitFor(range.reduce((max, value) => Number.isFinite(value) ? Math.max(max, Math.abs(value)) : max, 0));
  const scale = unit?.scale ?? 1;
  const bar = plots[0]?.type === 'bar' && plots.filter(plot => plot.type === 'bar').length === 1 ? plots[0] : null;
  const trailingNumber = value => value.match(/^(.+?)\s+(\d+)$/u);
  const valuesInNames = Boolean(bar && xAxis.categories?.every((name, i) =>
    trailingNumber(name) && Number(trailingNumber(name)[2]) === bar.data[i]?.[1]));
  const label = (value, discriminator = '') => {
    const trailing = valuesInNames && trailingNumber(value);
    const suffix = trailing ? ' ' + suffixFor(Number(trailing[2])) : '';
    return shorten(trailing ? trailing[1] : value, compact.categoryLabelPx, sizes.labelFontSize,
                   discriminator + suffix);
  };
  const names = new Map(), used = new Set();
  for (const value of xAxis.categories ?? []) {
    if (names.has(value)) continue;
    let projected = label(value);
    for (let id = names.size + 1; used.has(projected); ++id) {
      projected = label(value, ' (' + id + ')');
    }
    names.set(value, projected);
    used.add(projected);
  }
  const quote = value => JSON.stringify(value);
  // Mermaid's XY grammar uses decimal literals, not exponent notation.
  const decimal = value => {
    const [coefficient, exponent] = String(value).split('e');
    if (!exponent) return coefficient;
    const sign = value < 0 ? '-' : '';
    const parts = coefficient.replace('-', '').split('.');
    const digits = parts.join('');
    const at = parts[0].length + Number(exponent);
    if (at <= 0) return sign + '0.' + '0'.repeat(-at) + digits;
    if (at >= digits.length) return sign + digits + '0'.repeat(at - digits.length);
    return sign + digits.slice(0, at) + '.' + digits.slice(at);
  };
  const axisTitle = (value, suffix = '', budget = compact.axisTitlePx) => {
    const text = shorten(value || '', budget, sizes.titleFontSize, suffix).trim();
    return text ? quote(text) + ' ' : '';
  };
  const left = xAxis.categories ? '[' + xAxis.categories.map(value => quote(names.get(value))).join(', ') + ']'
    : decimal(xAxis.min) + ' --> ' + decimal(xAxis.max);
  const dropped = [];
  const lines = [horizontal ? 'xychart horizontal' : 'xychart'];
  if (title) lines.push('title ' + quote(shorten(title, compact.titleLabelPx, sizes.titleFontSize)));
  if (accTitle || title) lines.push('accTitle: ' + (accTitle || title).replace(/[\r\n]/g, ' '));
  lines.push('x-axis ' + axisTitle(xAxis.title) + left);
  lines.push('y-axis ' + axisTitle(yAxis.title, unit ? ' (' + unit.suffix + ')' : '',
             horizontal ? compact.numericAxisTitlePx : compact.axisTitlePx) +
             decimal(yAxis.min / scale) + ' --> ' + decimal(yAxis.max / scale));
  const valuesVisible = Boolean(authored.showDataLabel || (bar && !valuesInNames));
  // A lone bar series can name each value on its row. For a combined plot,
  // keep the scale so line values are also readable.
  const rowNamesScale = horizontal && plots.length === 1 && (valuesInNames || (bar && valuesVisible));
  for (const plot of plots) {
    const numbers = [...plot.data];
    while (numbers.length && !Number.isFinite(numbers.at(-1)[1])) numbers.pop();
    lines.push(plot.type + ' [' + numbers.map(([,value], i) => {
      const original = plot.pointLabels?.[i];
      const point = original ? shorten(original, compact.pointLabelPx, sizes.dataLabelFontSize) : '';
      if (original && original !== point) dropped.push(original);
      return decimal(value / scale) + (point ? ' ' + quote(point) : '');
    }).join(', ') + ']');
  }
  const originals = [...names].filter(([before, after]) => before !== after).map(([before, after]) => after + ': ' + before);
  const note = [description, xAxis.title, yAxis.title, ...originals, ...dropped].filter(Boolean)
    .map(s => s.replace(/[{}\r\n]+/g, ' ')).join('; ');
  if (note) lines.push('accDescr { ' + note + ' }');
  return {body:lines.join('\n'), horizontal, xy:{...authored,
    showDataLabel: valuesVisible, showDataLabelOutsideBar:false,
    yAxis:rowNamesScale ? {...authored.yAxis, showLabel:false, showTick:false} : authored.yAxis}};
}

async function bookFitXY({front, body, style, css}) {
  const {sizes, compact, minTextContrast, minSeriesContrast} = style;
  const own = document.createElement('style');
  own.textContent = css;
  document.head.append(own);
  const host = document.createElement('div');
  document.body.append(host);
  const html = document.documentElement;
  const axis = (authored, padding, rotation = 0) => ({
    ...authored, labelFontSize: sizes.labelFontSize, labelPadding: padding, labelRotation: rotation,
    titleFontSize: sizes.titleFontSize, titlePadding: sizes.titlePadding,
    tickLength: sizes.tickLength, axisLineWidth: sizes.axisLineWidth, tickWidth: sizes.axisLineWidth
  });
  const config = front.config ?? {};
  let xy = config.xyChart ?? {};
  const {width} = sizes;
  let {height, labelPadding, plotReservedSpacePercent} = sizes;
  let rotation = 0, compacted = false;
  const sourceFor = () => {
    const entries = {...front, config: {
      ...config, fontFamily: sizes.fontFamily,
      xyChart: {...xy, width, height, titleFontSize: sizes.titleFontSize,
        titlePadding: sizes.titlePadding, plotReservedSpacePercent,
        xAxis: axis(xy.xAxis, labelPadding, rotation), yAxis: axis(xy.yAxis, labelPadding)}
    }};
    // JSON flow values are valid Mermaid YAML; this retains author options without duplicate keys.
    return '---\n' + Object.entries(entries).map(([key, value]) =>
      JSON.stringify(key) + ': ' + JSON.stringify(value)).join('\n') + '\n---\n' + body;
  };

  const rgb = value => value.match(/[\d.]+/g)?.slice(0, 3).map(Number);
  const luminance = value => {
    const channels = rgb(value);
    if (channels?.length !== 3) return NaN;
    const [r, g, b] = channels.map(n => n / 255).map(v =>
      v <= 0.04045 ? v / 12.92 : ((v + 0.055) / 1.055) ** 2.4);
    return 0.2126*r + 0.7152*g + 0.0722*b;
  };
  const ratio = (a, b) => (Math.max(a, b) + 0.05) / (Math.min(a, b) + 0.05);
  const grow = n => Math.min(sizes.maxDimension, Math.ceil(n * (1 + sizes.growthPercent / 100)));
  const fit = (svg, horizontal, data) => {
    const gap = sizes.labelGap;
    const left = '.left-axis';
    const other = horizontal ? '.top-axis' : '.bottom-axis';
    const bounds = svg.getBoundingClientRect();
    const texts = [...svg.querySelectorAll('text')].filter(node => node.textContent.trim());
    const boxes = texts.map(node => {
      const {left, top, right, bottom} = node.getBoundingClientRect();
      const outline = node.closest('.plot') ? sizes.dataLabelOutline / 2 : 0;
      return {node, left: left-outline, right: right+outline, top: top-outline, bottom: bottom+outline};
    });
    let wider = false, taller = false, extraLeft = 0, crowdedCategories = false;
    const checkAxis = (selector, model, options) => {
      const axis = svg.querySelector(selector);
      const count = axis?.querySelectorAll('.label > text').length ?? 0;
      // Mermaid may silently omit the whole axis label group when it cannot allocate it.
      const needed = options?.showLabel === false ? 0 :
        model.categories ? new Set(model.categories).size : 1;
      const titleMissing = model.title?.trim() && options?.showTitle !== false &&
                           !axis?.querySelector('.title > text');
      if (count < needed || titleMissing) {
        if (selector === left) wider = true;
        else taller = true;
      }
    };
    checkAxis(left, horizontal ? data.xAxis : data.yAxis, horizontal ? xy.xAxis : xy.yAxis);
    checkAxis(other, horizontal ? data.yAxis : data.xAxis, horizontal ? xy.yAxis : xy.xAxis);
    if (data.title?.trim() && xy.showTitle !== false && !svg.querySelector('.chart-title > text')) taller = true;

    const pointLabel = node => node.closest('.plot .labels');
    for (const [i, a] of boxes.entries()) {
      if (a.left < bounds.left && a.node.closest(left + ' .label')) {
        extraLeft = Math.max(extraLeft, Math.ceil(bounds.left - a.left + gap));
        wider = true;
      } else if (a.left < bounds.left || a.right > bounds.right) {
        wider = true;
        if (!horizontal && a.node.closest(other + ' .label')) crowdedCategories = true;
      }
      if (a.top < bounds.top || a.bottom > bounds.bottom) taller = true;
      for (let j = 0; j < i; ++j) {
        const b = boxes[j];
        if (a.left < b.right + gap && b.left < a.right + gap &&
            a.top < b.bottom + gap && b.top < a.bottom + gap) {
          if ((a.node.closest(left) && b.node.closest(left)) ||
              (horizontal && (pointLabel(a.node) || pointLabel(b.node)))) taller = true;
          else if (a.node.closest(other) && b.node.closest(other) &&
                   a.node.closest('.label') && b.node.closest('.label')) {
            wider = true;
            if (!horizontal) crowdedCategories = true;
          }
          else { wider = true; taller = true; }
        }
      }
    }
    return {wider, taller, extraLeft, crowdedCategories};
  };

  const render = async (source, index) => {
    host.replaceChildren();
    host.style.width = width + 'px';
    const {svg} = await mermaid.render('book-xy-' + index, source, host);
    host.innerHTML = svg;
    const chart = host.querySelector('svg[aria-roledescription=xychart]');
    if (!chart) throw Error('Missing xychart SVG');
    await document.fonts.ready;
    return chart;
  };

  mermaid.initialize({startOnLoad:false, securityLevel:'strict'});
  const initial = await mermaid.mermaidAPI.getDiagramFromText(sourceFor());
  let defaultHorizontal = (xy.chartOrientation ?? initial.db.getChartConfig().chartOrientation) === 'horizontal';
  // Mermaid's parser and renderer do not see front matter at the same stage.
  const orientation = svg => svg.querySelector('.top-axis') ? true :
    svg.querySelector('.bottom-axis') ? false : defaultHorizontal;
  let data = {...initial.db.getXYChartData(), title: initial.db.getDiagramTitle(),
              accTitle: initial.db.getAccTitle(), description: initial.db.getAccDescription()};
  for (let i = 0; i < sizes.attempts; ++i) {
    const source = sourceFor();
    html.dataset.theme = 'light';
    const light = await render(source, i + '-light');
    const {wider, taller, extraLeft, crowdedCategories} = fit(light, orientation(light), data);
    if (!wider && !taller) {
      for (const theme of ['light', 'dark']) {
        html.dataset.theme = theme;
        const chart = theme === 'light' ? light : await render(source, i + '-dark');
        const boxes = fit(chart, orientation(chart), data);
        if (boxes.wider || boxes.taller) return {fault:'mermaid-xychart-label-fit'};
        const bg = luminance(getComputedStyle(chart.querySelector('.background')).fill);
        const contrast = (node, property, minimum) =>
          ratio(bg, luminance(getComputedStyle(node)[property])) >= minimum;
        const labels = [...chart.querySelectorAll('text')];
        const axes = [...chart.querySelectorAll(':is(.left-axis,.bottom-axis,.top-axis,.right-axis) path')];
        const bars = [...chart.querySelectorAll('.plot > [class^=bar-plot-] > rect')];
        const lines = [...chart.querySelectorAll('.plot > [class^=line-plot-] > path')];
        if (!labels.every(node => contrast(node, 'fill', minTextContrast)) ||
            !axes.every(node => contrast(node, 'stroke', minTextContrast)) ||
            !bars.every(node => contrast(node, 'fill', minSeriesContrast)) ||
            !lines.every(node => contrast(node, 'stroke', minSeriesContrast) &&
              Number.parseFloat(getComputedStyle(node).strokeWidth) >= sizes.lineWidth)) {
          return {fault:'mermaid-xychart-contrast'};
        }
      }
      return {source, width};
    }
    if (wider && !compacted) {
      const plan = compactXY(data, xy, sizes, compact, orientation(light));
      ({body, xy, horizontal:defaultHorizontal} = plan);
      labelPadding = compact.labelPadding;
      plotReservedSpacePercent = defaultHorizontal ? compact.horizontalPlotReservedSpacePercent :
        compact.verticalPlotReservedSpacePercent;
      compacted = true;
      const parsed = await mermaid.mermaidAPI.getDiagramFromText(sourceFor());
      data = {...parsed.db.getXYChartData(), title: parsed.db.getDiagramTitle()};
      continue;
    }
    if (!rotation && crowdedCategories && sizes.categoryRotation) {
      rotation = sizes.categoryRotation;
      continue;
    }
    const nextHeight = grow(height);
    if (nextHeight === height && !extraLeft) break;
    labelPadding += extraLeft;
    height = nextHeight;
  }
  return {fault:'mermaid-xychart-label-fit'};
}

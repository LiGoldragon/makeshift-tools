// Build-time only. The page still gives the artifact renderer live Mermaid.

async function bookFitXY({front, body, style, css}) {
  const {sizes, minTextContrast, minSeriesContrast} = style;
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
  let rotation = 0, reflowed = false, caption = null, axisCaption = null;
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
    let wider = false, taller = false, extraLeft = 0, crowdedCategories = false, missingYTitle = false;
    const checkAxis = (selector, model, options) => {
      const axis = svg.querySelector(selector);
      const count = axis?.querySelectorAll('.label > text').length ?? 0;
      // Mermaid may silently omit the whole axis label group when it cannot allocate it.
      const needed = options?.showLabel === false ? 0 :
        model.categories ? new Set(model.categories).size : 1;
      const titleMissing = model.title?.trim() && options?.showTitle !== false &&
                           !axis?.querySelector('.title > text');
      if (model === data.yAxis && titleMissing) missingYTitle = true;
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
    return {wider, taller, extraLeft, crowdedCategories, missingYTitle};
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
  const originalHorizontal = (xy.chartOrientation ?? initial.db.getChartConfig().chartOrientation) === 'horizontal';
  let horizontal = originalHorizontal;
  const orientation = svg => svg.querySelector('.top-axis') ? true :
    svg.querySelector('.bottom-axis') ? false : horizontal;
  const data = {...initial.db.getXYChartData(), title: initial.db.getDiagramTitle()};
  const namedBarValues = data.plots.length === 1 && data.plots[0].type === 'bar' &&
    data.xAxis.categories?.every((name, i) => {
      const value = name.match(/\s([+-]?\d+(?:\.\d+)?)$/u);
      return value && Number(value[1]) === data.plots[0].data[i]?.[1];
    });
  for (let i = 0; i < sizes.attempts; ++i) {
    const source = sourceFor();
    html.dataset.theme = 'light';
    const light = await render(source, i + '-light');
    const {wider, taller, extraLeft, crowdedCategories, missingYTitle} = fit(light, orientation(light), data);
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
      return {source, width, caption, axisCaption};
    }
    if (wider && !reflowed) {
      reflowed = true;
      horizontal = orientation(light) || (Boolean(data.xAxis.categories) && data.plots.some(plot => plot.type === 'bar'));
      if (horizontal && !orientation(light)) {
        body = body.replace(/^(\s*xychart(?:-beta)?)\b(?:[ \t]+vertical\b)?/m, '$1 horizontal');
        xy = {...xy, chartOrientation:'horizontal'};
      }
      plotReservedSpacePercent = horizontal ? sizes.horizontalPlotReservedSpacePercent :
        sizes.verticalPlotReservedSpacePercent;
      labelPadding = sizes.reflowLabelPadding;
      // Native XY SVG text is single-line. The title can wrap in the chart's
      // HTML frame while the unchanged Mermaid source still drives the plot.
      if (data.title?.trim() && xy.showTitle !== false) {
        caption = data.title;
        xy = {...xy, showTitle:false};
      }
      // These ticks are inferred, not authored. The bars already have their
      // exact values printed in their authored row names.
      if (horizontal && namedBarValues) {
        xy = {...xy, yAxis:{...xy.yAxis, showLabel:false, showTick:false}};
      }
      continue;
    }
    if (missingYTitle) {
      axisCaption = data.yAxis.title;
      xy = {...xy, yAxis:{...xy.yAxis, showTitle:false}};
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

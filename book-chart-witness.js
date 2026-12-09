// Internal to the pinned browser. Mount the complete page, not a standalone SVG.
async function bookChartWitness({html, settings, authored}) {
  const {widths, height, tolerancePx: t, readableMinPx} = settings;
  const findings = [], views = [];
  const clean = s => s.replace(/\s+/g, ' ').trim();
  const labelText = node => {
    const read = part => {
      if (part.nodeType === 3) return part.data;
      if (part.nodeType !== 1) return '';
      if (part.localName === 'br') return ' ';
      const text = [...part.childNodes].map(read).join('');
      const line = part.localName === 'tspan' && part.hasAttribute('x') &&
        (part.hasAttribute('y') || part.hasAttribute('dy'));
      return line || ['p', 'div'].includes(part.localName) ? ' ' + text + ' ' : text;
    };
    return clean(read(node));
  };
  const read = (root, selector) => [...root.querySelectorAll(selector)].map(labelText).filter(Boolean);
  const whole = value => value ? [clean(value)].filter(Boolean) : [];
  const nonXYLabels = svg => read(svg, 'text, foreignObject').sort();
  const reference = [];

  const loadView = async (width, theme) => {
    const frame = document.createElement('iframe');
    frame.style.cssText = `display:block;border:0;width:${width}px;height:${height}px`;
    // Permit only our pinned script, not scripts in the document being inspected.
    const nonce = crypto.randomUUID();
    const allowed = "default-src 'none'; script-src 'nonce-" + nonce +
      "'; style-src 'unsafe-inline'; img-src data:; font-src data:; base-uri 'none'";
    const doctype = html.match(/^\uFEFF?\s*<!doctype[^>]*>/i)?.[0] ?? '';
    frame.srcdoc = `${doctype}<meta http-equiv="Content-Security-Policy" content="${allowed}">${html.slice(doctype.length)}`;
    try {
      await new Promise(resolve => { frame.onload = resolve; document.body.append(frame); });
      const win = frame.contentWindow, doc = frame.contentDocument;
      doc.documentElement.dataset.theme = theme;
      const script = doc.createElement('script');
      script.nonce = nonce;
      script.src = new URL('mermaid.js', location.href).href;
      await new Promise((resolve, reject) => {
        script.onload = resolve; script.onerror = reject; doc.head.append(script);
      });
      const mermaid = win.mermaid;
      mermaid.initialize({startOnLoad:false, theme:'base', securityLevel:'strict', deterministicIds:true});
      const nodes = [...doc.querySelectorAll('pre.mermaid')];
      if (authored && authored.length !== nodes.length) {
        findings.push({width, theme, reason:'mermaid-chart-count-mismatch', expected:authored.length, actual:nodes.length});
      }
      for (const [i, node] of nodes.entries()) {
        if (reference[i]) continue;
        const source = authored ? authored[i] : node.textContent;
        if (source == null) continue;
        const parsed = await mermaid.parse(source);
        if (parsed.diagramType === 'xychart') {
          const {db} = await mermaid.mermaidAPI.getDiagramFromText(source);
          const {xAxis, yAxis, plots} = db.getXYChartData();
          const options = parsed.config?.xyChart ?? {};
          reference[i] = {xy:true,
            title:options.showTitle === false && (authored || !node.parentElement.querySelector('.book-xy-title')) ?
              [] : whole(db.getDiagramTitle()),
            xTitle:options.xAxis?.showTitle === false ? [] : whole(xAxis.title),
            yTitle:options.yAxis?.showTitle === false && (authored || !node.parentElement.querySelector('.book-xy-axis-title')) ?
              [] : whole(yAxis.title),
            categorical:xAxis.categories ? (options.xAxis?.showLabel === false ? [] :
              [...new Set(xAxis.categories.map(clean))]) : null,
            point:plots.flatMap(plot => (plot.pointLabels ?? []).filter(Boolean).map(clean)),
            bar:options.showDataLabel ? plots.filter(plot => plot.type === 'bar').flatMap(plot =>
              plot.data.map(([,value]) => value).filter(Number.isFinite).map(String)) : []};
        } else if (authored) {
          // The original grammar renders its own canonical visible text; this
          // handles HTML labels, escaping and rich text without parsing syntax twice.
          const host = doc.createElement('div');
          host.style.cssText = 'position:absolute;visibility:hidden;max-width:none';
          doc.body.append(host);
          try {
            const {svg} = await mermaid.render('book-reference-' + i, source, host);
            host.innerHTML = svg;
            reference[i] = {labels:nonXYLabels(host)};
          } finally { host.remove(); }
        }
      }
      await mermaid.run({nodes, suppressErrors:false});
      await doc.fonts.ready;
      return nodes.map((node, i) => {
        const svg = node.querySelector(':scope > svg');
        const sec = {chart:i+1, width, theme};
        const issue = (reason, detail) => findings.push({...sec, reason, ...detail});
        if (!svg) { issue('mermaid-visible-svg-missing', {}); return null; }

        const chartBox = svg.getBoundingClientRect();
        const xy = svg.getAttribute('aria-roledescription') === 'xychart';
        const caption = node.parentElement.matches('.book-xy') ?
          node.parentElement.querySelector(':scope > .book-xy-title') : null;
        const axisCaption = node.parentElement.matches('.book-xy') ?
          node.parentElement.querySelector(':scope > .book-xy-axis-title') : null;
        const clippedBy = value => ['auto','clip','hidden','scroll'].includes(value);
        const boundsFor = (target, base = chartBox) => {
          const box = {left: Math.max(base.left, 0), right: Math.min(base.right, width),
            top:base.top, bottom:base.bottom};
          for (let e = target; e; e = e.parentElement) {
            const css = win.getComputedStyle(e);
            const x = clippedBy(css.overflowX), y = clippedBy(css.overflowY);
            if (!x && !y) continue;
            const r = e.getBoundingClientRect();
            if (x) { box.left = Math.max(box.left, r.left); box.right = Math.min(box.right, r.right); }
            if (y) { box.top = Math.max(box.top, r.top); box.bottom = Math.min(box.bottom, r.bottom); }
          }
          return box;
        };
        const clip = (r, b) => r.left < b.left - t || r.right > b.right + t ||
                              r.top < b.top - t || r.bottom > b.bottom + t;
        const glyphBox = (rect, transform) => {
          const corners = [[rect.x,rect.y],[rect.x+rect.width,rect.y],
                          [rect.x,rect.y+rect.height],[rect.x+rect.width,rect.y+rect.height]]
            .map(([x,y]) => ({x:transform.a*x+transform.c*y+transform.e, y:transform.b*x+transform.d*y+transform.f}));
          return {left:Math.min(...corners.map(p=>p.x)), right:Math.max(...corners.map(p=>p.x)),
                  top:Math.min(...corners.map(p=>p.y)), bottom:Math.max(...corners.map(p=>p.y))};
        };
        const labels = [];
        const checkFont = (value, fontPx) => {
          if (!(fontPx >= readableMinPx)) {
            issue('mermaid-label-below-reading-minimum', {label:value, fontPx, minimumPx:readableMinPx});
          }
        };
        const checkHtml = (target, base, scale) => {
          const walk = doc.createTreeWalker(target, win.NodeFilter.SHOW_TEXT);
          for (let text = walk.nextNode(); text; text = walk.nextNode()) {
            const value = clean(text.data);
            if (!value) continue;
            const range = doc.createRange();
            range.selectNodeContents(text);
            const bounds = boundsFor(text.parentElement, base);
            const rects = [...range.getClientRects()];
            if (!rects.length || rects.some(rect => clip(rect, bounds))) {
              issue('mermaid-label-clipped', {label:value});
            }
            const fontPx = Number.parseFloat(win.getComputedStyle(text.parentElement).fontSize) * scale;
            checkFont(value, fontPx);
            labels.push({text:value, fontPx,
              left: Math.min(...rects.map(r => r.left-bounds.left)),
              right: Math.min(...rects.map(r => bounds.right-r.right))});
          }
        };
        if (caption) checkHtml(caption, caption.getBoundingClientRect(), 1);
        if (axisCaption) checkHtml(axisCaption, axisCaption.getBoundingClientRect(), 1);
        for (const text of svg.querySelectorAll('text')) {
          const value = labelText(text);
          if (!value) continue;
          const full = text.getBoundingClientRect(), bounds = boundsFor(text);
          const transform = text.getScreenCTM(), count = text.getNumberOfChars();
          let cut = !transform || !count || clip(full, bounds);
          for (let n = 0; !cut && n < count; ++n) {
            cut = clip(glyphBox(text.getExtentOfChar(n), transform), bounds);
          }
          if (cut) issue('mermaid-label-clipped', {label:value, labelLeft:full.left, visibleLeft:bounds.left});
          const cssFont = Number.parseFloat(win.getComputedStyle(text).fontSize);
          const fontPx = cssFont * (transform ? Math.hypot(transform.c, transform.d) : 0);
          checkFont(value, fontPx);
          labels.push({text:value, fontPx, left:full.left-bounds.left, right:bounds.right-full.right});
        }
        for (const foreign of svg.querySelectorAll('foreignObject')) {
          const matrix = foreign.getScreenCTM();
          checkHtml(foreign, chartBox, matrix ? Math.hypot(matrix.c, matrix.d) : 0);
        }
        const compare = (role, expected, actual) => {
          if (expected.length === actual.length && expected.every((label, j) => label === actual[j])) return;
          const at = Array.from({length:Math.max(expected.length, actual.length)}, (_, j) => j)
            .find(j => expected[j] !== actual[j]);
          issue('mermaid-label-text-mismatch', {role, index:at + 1,
            expected:expected[at] ?? null, actual:actual[at] ?? null});
        };
        const horizontal = Boolean(svg.querySelector('.top-axis'));
        const x = horizontal ? '.left-axis' : '.bottom-axis';
        const y = horizontal ? '.top-axis' : '.left-axis';
        const drawnAxis = xy ? read(svg, x + ' .label > text') : [];
        const expected = reference[i];
        if (expected?.xy) {
          const chartTitle = read(svg, '.chart-title > text');
          if (caption) chartTitle.unshift(labelText(caption));
          compare('title', expected.title, chartTitle);
          compare('x-axis-title', expected.xTitle, read(svg, x + ' .title > text'));
          const yTitle = read(svg, y + ' .title > text');
          if (axisCaption) yTitle.unshift(labelText(axisCaption));
          compare('y-axis-title', expected.yTitle, yTitle);
          if (expected.categorical) compare('categories', expected.categorical, drawnAxis);
          compare('point-labels', expected.point, read(svg, '.plot .labels > text'));
          compare('bar-values', expected.bar, read(svg, '.plot > [class^=bar-plot-] > text'));
        } else if (expected) {
          compare('labels', expected.labels, nonXYLabels(svg));
        }
        return {chart:i+1, labels, categorical:drawnAxis};
      });
    } finally { frame.remove(); }
  };

  for (const width of widths) {
    for (const theme of ['light','dark']) {
      views.push({width, theme, charts:await loadView(width, theme)});
    }
  }
  return {findings, views};
}

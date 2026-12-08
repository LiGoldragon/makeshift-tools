// Internal to the pinned browser. Mount the complete page, not a standalone SVG.
async function bookChartWitness({html, settings}) {
  const {widths, height, tolerancePx: t, readableMinPx} = settings;
  const findings = [], views = [];
  const clean = s => s.replace(/\s+/g, ' ').trim();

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
      const expected = [];
      for (const node of nodes) {
        const source = node.textContent;
        const parsed = await mermaid.parse(source);
        const xy = parsed.diagramType === 'xychart' && parsed.config?.xyChart?.xAxis?.showLabel !== false;
        expected.push(xy ? (await mermaid.mermaidAPI.getDiagramFromText(source)).db.getXYChartData().xAxis.categories : null);
      }
      await mermaid.run({nodes, suppressErrors:false});
      await doc.fonts.ready;
      return nodes.map((node, i) => {
        const svg = node.querySelector(':scope > svg');
        const sec = {chart:i+1, width, theme};
        const issue = (reason, detail) => findings.push({...sec, reason, ...detail});
        if (!svg) { issue('mermaid-visible-svg-missing', {}); return null; }

        const chartBox = svg.getBoundingClientRect();
        const clippedBy = value => ['auto','clip','hidden','scroll'].includes(value);
        const boundsFor = target => {
          const box = {left: Math.max(chartBox.left, 0), right: Math.min(chartBox.right, width),
            top:chartBox.top, bottom:chartBox.bottom};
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
        for (const text of svg.querySelectorAll('text')) {
          const value = clean(text.textContent);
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
          if (svg.getAttribute('aria-roledescription') === 'xychart' && !(fontPx >= readableMinPx)) {
            issue('mermaid-label-below-reading-minimum', {label:value, fontPx, minimumPx:readableMinPx});
          }
          labels.push({text:value, fontPx, left:full.left-bounds.left, right:bounds.right-full.right});
        }
        for (const foreign of svg.querySelectorAll('foreignObject')) {
          const walk = doc.createTreeWalker(foreign, win.NodeFilter.SHOW_TEXT);
          for (let text = walk.nextNode(); text; text = walk.nextNode()) {
            if (!clean(text.data)) continue;
            const range = doc.createRange();
            range.selectNodeContents(text);
            const bounds = boundsFor(text.parentElement);
            const full = [...range.getClientRects()];
            const value = clean(text.data);
            if (!full.length || full.some(rect => clip(rect, bounds))) {
              issue('mermaid-label-clipped', {label:value});
            }
            labels.push({text:value,
              left: Math.min(...full.map(r => r.left-bounds.left)),
              right: Math.min(...full.map(r => bounds.right-r.right))});
          }
        }
        const axis = svg.querySelector('.top-axis') ? '.left-axis' : '.bottom-axis';
        const drawnAxis = [...svg.querySelectorAll(axis + ' .label>text')].map(e => clean(e.textContent));
        // If showLabel was explicitly false the parser's parsed configuration
        // marks that below; otherwise zero drawn categories is also a cut label.
        if (expected[i]) {
          const absent = [...new Set(expected[i].map(clean))].filter(label => !drawnAxis.includes(label));
          for (const label of absent) issue('mermaid-label-text-mismatch', {label});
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

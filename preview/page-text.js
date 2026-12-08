(() => {
  const blocks = [], unsupported = [], unsupportedCharts = [];
  const text = el => el.innerText ?? el.textContent;
  const prose = (kind, el) => blocks.push({kind, text: text(el)});
  const visible = el => {
    const css = getComputedStyle(el);
    return css.display !== 'none' && css.visibility === 'visible' && el.getClientRects().length > 0;
  };
  const chart = (el) => {
    const svg = el.querySelector('svg.flowchart');
    if (!svg) {
      unsupportedCharts.push('a Mermaid block is not a mounted flowchart');
      return;
    }
    const nodes = [...svg.querySelectorAll('g.nodes > g.node')].flatMap(node => {
      const id = /^mermaid-\d+-flowchart-(\w+)-\d+$/.exec(node.id)?.[1];
      const label = node.querySelector('.nodeLabel');
      if (!id || !label) {
        unsupportedCharts.push('a flowchart node has no comparable rendered label/identity: ' + node.id);
        return [];
      }
      return visible(label) ? [{id, text: text(label)}] : [];
    });
    const edges = [...svg.querySelectorAll('g.edgeLabels > g.edgeLabel')].flatMap(edge => {
      const label = edge.querySelector('foreignObject .edgeLabel, text');
      return label && visible(label) && text(label) ? [text(label)] : [];
    });
    blocks.push({kind: 'flowchart', nodes, edges});
  };
  for (const el of document.body.childNodes) {
    if (el.nodeType === Node.TEXT_NODE && /[^ \r\n\t\f]/.test(el.data)) {
      blocks.push({kind: 'body text', text: el.data});
    }
    if (el.nodeType !== Node.ELEMENT_NODE || !visible(el)) continue;
    const tag = el.localName;
    if (el.querySelector('img, svg, video, iframe, canvas, math') && !el.matches('pre.mermaid')) {
      unsupported.push('non-flowchart rendered media in ' + tag);
    } else if (/^h[1-6]$/.test(tag) || tag === 'p') {
      prose(tag, el);
    } else if (tag === 'ul' || tag === 'ol') {
      for (const item of el.children) {
        if (item.localName !== 'li' || item.querySelector('ol,ul,pre,table')) {
          unsupported.push('non-flat rendered list');
        } else if (visible(item)) {
          prose('item', item);
        }
      }
    } else if (tag === 'table') {
      for (const row of el.rows) {
        for (const cell of row.cells) if (visible(cell)) prose('cell', cell);
      }
    } else if (el.matches('pre.mermaid')) {
      chart(el);
    } else if (tag === 'pre' && el.firstElementChild?.localName === 'code') {
      // innerText, not the HTML source: keep code whitespace as Chromium exposes it.
      prose('code', el.firstElementChild);
    } else if (el.matches('div.mermaidTooltip') && !text(el).trim()) {
      // Widget created by the pinned local mount, empty without hover.
    } else if (!['hr', 'meta', 'script', 'style'].includes(tag)) {
      unsupported.push('unrecognized rendered block ' + tag + '#' + el.id + '.' + el.className + ': ' + text(el).slice(0,80));
    }
  }
  return {blocks, unsupported, unsupported_charts: unsupportedCharts};
})

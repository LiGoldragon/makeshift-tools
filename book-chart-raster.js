// Runs only in the isolated renderer, never in a published page.
window.bookChartPicture = async (source, index, capture) => {
  const host = document.querySelector('#chart');
  document.documentElement.style.background = capture.background;
  host.replaceChildren();
  host.removeAttribute('style');
  const { svg } = await window.mermaid.render('book-chart-' + index, source, host);
  host.innerHTML = svg;
  const chart = host.querySelector('svg');
  if (!chart) return { fault: 'missingSvg' };
  const v = chart.viewBox.baseVal;
  if (![v.x, v.y, v.width, v.height].every(Number.isFinite) || v.width <= 0 || v.height <= 0) {
    return { fault: 'invalidViewBox' };
  }
  const width = Math.ceil(v.width), height = Math.ceil(v.height);
  // Keep the full canvas even when preferred sampling would be too large.
  const scale = Math.min(capture.preferredScale, capture.maxDimension / Math.max(width, height));
  Object.assign(host.style, { width: width + 'px', height: height + 'px' });
  Object.assign(chart.style, { display: 'block', width: '100%', height: '100%', maxWidth: 'none' });
  await document.fonts.ready;
  const b = chart.getBBox(), transform = chart.getCTM(), rect = chart.getBoundingClientRect();
  const t = capture.boundsTolerance;
  if (b.x < v.x - t || b.y < v.y - t || b.x + b.width > v.x + v.width + t ||
      b.y + b.height > v.y + v.height + t || Math.abs(transform.a - transform.d) > capture.scaleTolerance ||
      rect.left !== 0 || rect.top !== 0 || rect.width !== width || rect.height !== height) {
    return { fault: 'canvasMismatch' };
  }
  const labels = [...chart.querySelectorAll('title, desc, .node .nodeLabel, .edgeLabel .edgeLabel')];
  if (!labels.length) labels.push(...chart.querySelectorAll('.node text, text'));
  const names = [...new Set(labels.map(e => e.textContent.trim().replace(/\s+/g, ' ')).filter(Boolean))];
  return { width, height, scale, labels: names };
};

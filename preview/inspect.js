(async (bundleURL, allowMount) => {
  const pendingCharts = [...document.querySelectorAll('pre.mermaid')];
  let chartMountProblem = null;
  if (pendingCharts.length && !allowMount) {
    chartMountProblem = 'Mermaid is unmounted in unchanged preview mode';
  } else if (pendingCharts.length) {
    try {
      const script = document.createElement('script');
      script.src = bundleURL;
      await new Promise((resolve, reject) => {
        script.addEventListener('load', resolve);
        script.addEventListener('error', () => reject(Error('Pinned Mermaid bundle did not load')));
        document.head.append(script);
      });
      window.mermaid.initialize({startOnLoad:false, theme:'base', securityLevel:'strict'});
      await window.mermaid.run({nodes:pendingCharts, suppressErrors:false});
      if (pendingCharts.some(node => !node.querySelector('svg'))) {
        chartMountProblem = 'A Mermaid source did not mount';
      }
    } catch (error) {
      chartMountProblem = String(error);
    }
  }
  await document.fonts.ready;
  await Promise.all([...document.images].map(img => img.decode()));
  const rect = e => {
    const {x,y,width,height} = e.getBoundingClientRect();
    return {x,y,width,height};
  };
  const paint = node => {
    const cs = getComputedStyle(node);
    return {fill:cs.fill,stroke:cs.stroke,color:cs.color};
  };
  const shades = (...colors) => colors.map(value => {
    const rgb = value.match(/\d+(?:\.\d+)?/g)?.slice(0,3).map(Number);
    if (!rgb || rgb.length !== 3) return null;
    const linear = rgb.map(value => value/255).map(v => v <= .04045 ? v/12.92 : ((v+.055)/1.055)**2.4);
    return linear[0]*.2126 + linear[1]*.7152 + linear[2]*.0722;
  });
  const ratio = (a, b) => {
    const [x,y] = shades(a,b);
    return x === null || y === null ? null : (Math.max(x,y)+.05)/(Math.min(x,y)+.05);
  };
  const charts = pendingCharts.filter(node => node.querySelector('svg')).map(node => {
    const svg = node.querySelector('svg');
    const base = svg.viewBox.baseVal;
    const box = rect(svg);
    const geometry = e => {
      const child = rect(e);
      return {...child, within:child.x >= box.x-.75 && child.y >= box.y-.75 &&
        child.x+child.width <= box.x+box.width+.75 && child.y+child.height <= box.y+box.height+.75};
    };
    const nodes = [...svg.querySelectorAll('.node > .label-container')];
    const edges = [...svg.querySelectorAll('.flowchart-link')];
    const labels = nodes.flatMap(shape => [...shape.parentElement.querySelectorAll('.nodeLabel')].map(label => {
      const style = getComputedStyle(label);
      return {text:label.textContent.trim(), ...geometry(label),
        effective_px:parseFloat(style.fontSize)*box.width/base.width,
        contrast:ratio(style.color, paint(shape).fill), ...paint(label)};
    }));
    return {viewbox:[base.x,base.y,base.width,base.height], box, mount:rect(node),
      nodes:nodes.map(e => ({...geometry(e), ...paint(e)})),
      edges:edges.map(e => ({...geometry(e), ...paint(e)})),
      labels};
  });
  return {title:document.title, inner_width:innerWidth,
    content_width:document.documentElement.clientWidth,
    scroll_width:document.documentElement.scrollWidth,
    image_count:document.images.length,
    errors:window.previewErrors,
    mermaid_sources:pendingCharts.length, chart_mount_problem:chartMountProblem, charts};
})

window.previewErrors = [];
window.addEventListener('error', e => {
  window.previewErrors.push(e.message || `Unread resource: ${e.target?.src || e.target?.href || e.target?.tagName}`);
}, true);
window.addEventListener('unhandledrejection', e => window.previewErrors.push(String(e.reason)));
const reportPreviewError = console.error.bind(console);
console.error = (...messages) => {
  window.previewErrors.push(messages.map(String).join(' '));
  return reportPreviewError(...messages);
};

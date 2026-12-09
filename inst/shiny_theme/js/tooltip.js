// set the Bootstrap tooltip of a table cell or header, or remove it (empty message)
function setTooltip(el, message) {
  bootstrap.Tooltip.getInstance(el)?.dispose();
  if (message) new bootstrap.Tooltip(el, { title: message });
}

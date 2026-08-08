/**
 * Chart Export
 * Client-side export of the birth chart: PNG download and print-to-PDF.
 *
 * Handlers are DELEGATED (bound once on the document), matching the
 * pattern in chart-interactions.js, so they survive Shiny re-renders.
 * No dependencies beyond jQuery + standard DOM APIs.
 */

/* ============================================
   Show/hide export buttons with chart presence
   ============================================ */

/**
 * Find the chart SVG belonging to a given export control: the one inside
 * the same tab pane (or, failing that, the nearest shared container).
 * Multiple charts can exist at once (natal tab + synastry tab stay in the
 * DOM together), so document-global queries would grab the wrong one.
 */
function findOwnChartSvg(el) {
  const $scope = $(el).closest('.tab-pane, .synastry-panel, body');
  return $scope.find('svg.birth-chart')[0] || null;
}

function updateExportButtonVisibility() {
  $('.chart-export-buttons').each(function() {
    $(this).toggleClass('visible', findOwnChartSvg(this) !== null);
  });
}

// Re-check whenever Shiny inserts new output (fires after DOM update)
$(document).on('shiny:value shiny:connected', function() {
  // Defer one tick so the new uiOutput content is in the DOM
  setTimeout(updateExportButtonVisibility, 0);
});

/* ============================================
   PNG export
   ============================================ */

/**
 * Styles that must travel with the serialized SVG: external stylesheets
 * do not apply inside an <img> loaded from a Blob URL, so the classed
 * text elements would otherwise render with default (black, serif) or
 * inherit nothing at all.
 */
const CHART_EXPORT_STYLES = [
  'text { font-family: "Segoe UI", Helvetica, Arial, sans-serif; }',
  '.zodiac-symbol { font-size: 20px; fill: #4A5899; font-weight: 600; }',
  '.planet-symbol { font-size: 18px; fill: #4A5899; font-weight: 600; }',
  '.planet-group.outer .planet-symbol { font-size: 15px; fill: #7C6A8A; }',
  '.house-number { font-size: 14px; fill: #6C757D; font-weight: 500; }'
].join('\n');

/**
 * Build a standalone SVG string from the rendered chart:
 * explicit size, white background rect, and an inline style block.
 */
function buildStandaloneSvg(svgEl, size) {
  const clone = svgEl.cloneNode(true);

  // Ensure required namespace (present in the builder output, but cheap to guard)
  if (!clone.getAttribute('xmlns')) {
    clone.setAttribute('xmlns', 'http://www.w3.org/2000/svg');
  }

  // Explicit pixel size so the Image decodes at a known resolution
  clone.setAttribute('width', size);
  clone.setAttribute('height', size);

  // Work out drawing-coordinate extents from the viewBox (e.g. "0 0 600 600")
  const vb = (clone.getAttribute('viewBox') || '0 0 600 600')
    .trim().split(/[\s,]+/).map(Number);
  const vbX = vb[0] || 0;
  const vbY = vb[1] || 0;
  const vbW = vb[2] || 600;
  const vbH = vb[3] || 600;

  // Inline style block so text renders without the page stylesheets
  const styleEl = document.createElementNS('http://www.w3.org/2000/svg', 'style');
  styleEl.textContent = CHART_EXPORT_STYLES;
  clone.insertBefore(styleEl, clone.firstChild);

  // White background rect behind everything (PNG is otherwise transparent)
  const bgRect = document.createElementNS('http://www.w3.org/2000/svg', 'rect');
  bgRect.setAttribute('x', vbX);
  bgRect.setAttribute('y', vbY);
  bgRect.setAttribute('width', vbW);
  bgRect.setAttribute('height', vbH);
  bgRect.setAttribute('fill', '#FFFFFF');
  clone.insertBefore(bgRect, styleEl.nextSibling);

  return new XMLSerializer().serializeToString(clone);
}

/**
 * Trigger a browser download of a Blob via a temporary anchor.
 */
function downloadBlob(blob, filename) {
  const url = URL.createObjectURL(blob);
  const a = document.createElement('a');
  a.href = url;
  a.download = filename;
  document.body.appendChild(a);
  a.click();
  document.body.removeChild(a);
  URL.revokeObjectURL(url);
}

$(document).on('click', '.export-png-btn', function(e) {
  e.preventDefault();

  const svgEl = findOwnChartSvg(this);
  if (!svgEl) return; // no chart rendered yet - no-op

  const EXPORT_SIZE = 1200; // 2x the native 600px chart
  const svgString = buildStandaloneSvg(svgEl, EXPORT_SIZE);

  const svgBlob = new Blob([svgString], { type: 'image/svg+xml;charset=utf-8' });
  const svgUrl = URL.createObjectURL(svgBlob);

  const img = new Image();
  img.onload = function() {
    URL.revokeObjectURL(svgUrl);

    const canvas = document.createElement('canvas');
    canvas.width = EXPORT_SIZE;
    canvas.height = EXPORT_SIZE;
    const ctx = canvas.getContext('2d');
    ctx.drawImage(img, 0, 0, EXPORT_SIZE, EXPORT_SIZE);

    canvas.toBlob(function(pngBlob) {
      if (pngBlob) downloadBlob(pngBlob, 'birth-chart.png');
    }, 'image/png');
  };
  img.onerror = function() {
    URL.revokeObjectURL(svgUrl);
    console.error('Chart export failed: SVG could not be rasterized.');
  };
  img.src = svgUrl;
});

/* ============================================
   Print / Save as PDF
   ============================================ */

$(document).on('click', '.export-print-btn', function(e) {
  e.preventDefault();
  window.print();
});

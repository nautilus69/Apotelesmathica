/**
 * Chart Interactions
 * Handles click events and tooltips for birth chart elements.
 *
 * All handlers are DELEGATED (bound once on the document) so they keep
 * working when the SVG is re-rendered by Shiny — direct binding on
 * 'shiny:value' fires before the new DOM is inserted and silently
 * attaches to nothing.
 */

$(document).on('shiny:connected', function() {
  console.log('Shiny connected - chart interactions ready');
});

/* ============================================
   Tooltip (single instance, single tracker)
   ============================================ */

function getTooltip() {
  let $tooltip = $('#chart-tooltip');
  if ($tooltip.length === 0) {
    $tooltip = $('<div id="chart-tooltip" class="chart-tooltip" role="tooltip"></div>');
    $('body').append($tooltip);
  }
  return $tooltip;
}

function showTooltipText(text, event) {
  const $tooltip = getTooltip();
  $tooltip.text(text).addClass('visible');
  if (event) positionTooltip(event.pageX, event.pageY);
}

function positionTooltip(pageX, pageY) {
  const $tooltip = getTooltip();
  // Keep the tooltip inside the viewport
  const pad = 15;
  let left = pageX + pad;
  let top = pageY + pad;
  const w = $tooltip.outerWidth();
  const h = $tooltip.outerHeight();
  if (left + w > $(window).scrollLeft() + $(window).width()) left = pageX - w - pad;
  if (top + h > $(window).scrollTop() + $(window).height()) top = pageY - h - pad;
  $tooltip.css({ left: left + 'px', top: top + 'px' });
}

function hideTooltip() {
  $('#chart-tooltip').removeClass('visible');
}

// One global tracker instead of stacking a new mousemove handler per hover
$(document).on('mousemove', function(e) {
  if ($('#chart-tooltip').hasClass('visible')) {
    positionTooltip(e.pageX, e.pageY);
  }
});

/* ============================================
   Planets
   ============================================ */

$(document).on('click', '.planet-group', function(e) {
  e.stopPropagation();
  handlePlanetClick($(this));
});

$(document).on('mouseenter', '.planet-group', function(e) {
  const $el = $(this);
  $el.addClass('hovered');
  highlightRelatedAspects($el, true);

  // Outer-ring planets carry their context in data-ring-label
  // ("Transit", "Progressed", "Person B", ...)
  const prefix = $el.data('chart') === 'outer' ? `${outerRingLabel($el)} ` : '';
  const tooltipText = `${prefix}${$el.data('planet')}: ${Number($el.data('longitude')).toFixed(1)}° ${$el.data('sign')}`;
  showTooltipText(tooltipText, e);
}).on('mouseleave', '.planet-group', function() {
  $(this).removeClass('hovered');
  highlightRelatedAspects($(this), false);
  hideTooltip();
});

function outerRingLabel($el) {
  return $el.data('ring-label') || 'Transit';
}

/**
 * Shiny input that should receive clicks from this element's chart:
 * charts inside the synastry panel report to the synastry module,
 * everything else to the natal info panel.
 */
function clickTargetInput($el) {
  return $el.closest('.synastry-panel').length > 0
    ? 'synastry-element_clicked'
    : 'info_panel-element_clicked';
}

function handlePlanetClick($element) {
  $('.planet-group').removeClass('selected');
  $element.addClass('selected');

  const planetName = $element.data('planet');
  const longitude = Number($element.data('longitude'));
  const sign = $element.data('sign');
  const isOuter = $element.data('chart') === 'outer';

  if (typeof Shiny !== 'undefined') {
    Shiny.setInputValue(clickTargetInput($element), {
      name: planetName,
      type: isOuter ? `${outerRingLabel($element)} Planet` : 'Planet',
      details: `${longitude.toFixed(2)}° in ${sign}`,
      description: getPlanetDescription(planetName)
    }, { priority: 'event' });
  }
}

/**
 * Highlight aspect lines connected to a planet, ring-aware:
 * - natal planets match natal aspect lines (either end) and cross-aspect
 *   lines on their natal end (data-planet1)
 * - outer-ring planets match only cross-aspect lines on their outer end
 *   (data-planet2), since both rings share body names
 */
function highlightRelatedAspects($planet, on) {
  const planetName = $planet.data('planet');
  const isOuter = $planet.data('chart') === 'outer';
  // Scope to the same SVG so multiple charts (tabs) don't cross-highlight
  const $svg = $planet.closest('svg');

  $svg.find('.aspect-line').each(function() {
    const $line = $(this);
    const isCross = $line.hasClass('cross-aspect-line');
    let related;
    if (isOuter) {
      related = isCross && $line.data('planet2') === planetName;
    } else {
      related = isCross
        ? $line.data('planet1') === planetName
        : ($line.data('planet1') === planetName || $line.data('planet2') === planetName);
    }
    if (related) $line.toggleClass('related', on);
  });
}

/* ============================================
   Zodiac segments
   ============================================ */

$(document).on('click', '.zodiac-segment', function(e) {
  e.stopPropagation();
  handleZodiacClick($(this));
});

$(document).on('mouseenter', '.zodiac-segment', function(e) {
  $(this).addClass('hovered');
  const sign = $(this).data('sign');
  showTooltipText(`${getZodiacSymbol(sign)} ${sign}`, e);
}).on('mouseleave', '.zodiac-segment', function() {
  $(this).removeClass('hovered');
  hideTooltip();
});

function handleZodiacClick($element) {
  const sign = $element.data('sign');

  if (typeof Shiny !== 'undefined') {
    Shiny.setInputValue(clickTargetInput($element), {
      name: sign,
      type: 'Zodiac Sign',
      details: getSignElement(sign),
      description: getSignDescription(sign)
    }, { priority: 'event' });
  }
}

/* ============================================
   Aspect lines & house lines
   ============================================ */

$(document).on('mouseenter', '.aspect-line', function(e) {
  $(this).addClass('hovered');
  const aspect = $(this).data('aspect');
  const p1 = $(this).data('planet1');
  const p2 = $(this).data('planet2');
  const label = p1 && p2
    ? `${p1} ${capitalizeFirst(aspect)} ${p2}`
    : capitalizeFirst(aspect);
  showTooltipText(label, e);
}).on('mouseleave', '.aspect-line', function() {
  $(this).removeClass('hovered');
  hideTooltip();
});

$(document).on('mouseenter', '.house-line', function() {
  $(this).addClass('hovered');
}).on('mouseleave', '.house-line', function() {
  $(this).removeClass('hovered');
});

/* ============================================
   Touch support (delegated)
   ============================================ */

if ('ontouchstart' in window) {
  $(document).on('touchstart', '.planet-group', function(e) {
    e.preventDefault();
    handlePlanetClick($(this));
  });

  $(document).on('touchstart', '.zodiac-segment', function(e) {
    e.preventDefault();
    handleZodiacClick($(this));
  });
}

/* ============================================
   Descriptions and symbols
   ============================================ */

function getPlanetDescription(planet) {
  const descriptions = {
    'Sun': 'The Sun represents your core identity, ego, and life force.',
    'Moon': 'The Moon represents your emotions, instincts, and subconscious.',
    'Mercury': 'Mercury represents communication, thinking, and mental processes.',
    'Venus': 'Venus represents love, beauty, harmony, and values.',
    'Mars': 'Mars represents energy, drive, and assertion.',
    'Jupiter': 'Jupiter represents expansion, growth, and wisdom.',
    'Saturn': 'Saturn represents structure, discipline, and responsibility.',
    'Uranus': 'Uranus represents innovation, change, and rebellion.',
    'Neptune': 'Neptune represents dreams, spirituality, and imagination.',
    'Pluto': 'Pluto represents transformation, power, and regeneration.',
    'North Node': 'The North Node represents your karmic path and soul\'s direction of growth.',
    'Lilith': 'Lilith (the Black Moon) represents your raw instincts, repressed desires, and untamed nature.',
    'Chiron': 'Chiron represents the wounded healer, your deepest wound and greatest gift.'
  };

  return descriptions[planet] || 'No description available.';
}

function getSignDescription(sign) {
  const descriptions = {
    'Aries': 'Aries is the first sign of the zodiac, representing initiative, courage, and leadership.',
    'Taurus': 'Taurus represents stability, sensuality, and material security.',
    'Gemini': 'Gemini represents communication, versatility, and curiosity.',
    'Cancer': 'Cancer represents emotion, nurturing, and home.',
    'Leo': 'Leo represents creativity, self-expression, and leadership.',
    'Virgo': 'Virgo represents analysis, service, and perfectionism.',
    'Libra': 'Libra represents balance, harmony, and relationships.',
    'Scorpio': 'Scorpio represents intensity, transformation, and depth.',
    'Sagittarius': 'Sagittarius represents expansion, philosophy, and adventure.',
    'Capricorn': 'Capricorn represents ambition, structure, and achievement.',
    'Aquarius': 'Aquarius represents innovation, humanitarianism, and independence.',
    'Pisces': 'Pisces represents compassion, spirituality, and imagination.'
  };

  return descriptions[sign] || 'No description available.';
}

function getSignElement(sign) {
  const elements = {
    'Aries': 'Fire sign, ruled by Mars',
    'Taurus': 'Earth sign, ruled by Venus',
    'Gemini': 'Air sign, ruled by Mercury',
    'Cancer': 'Water sign, ruled by the Moon',
    'Leo': 'Fire sign, ruled by the Sun',
    'Virgo': 'Earth sign, ruled by Mercury',
    'Libra': 'Air sign, ruled by Venus',
    'Scorpio': 'Water sign, ruled by Mars and Pluto',
    'Sagittarius': 'Fire sign, ruled by Jupiter',
    'Capricorn': 'Earth sign, ruled by Saturn',
    'Aquarius': 'Air sign, ruled by Saturn and Uranus',
    'Pisces': 'Water sign, ruled by Jupiter and Neptune'
  };

  return elements[sign] || '';
}

function getZodiacSymbol(sign) {
  const symbols = {
    'Aries': '♈',
    'Taurus': '♉',
    'Gemini': '♊',
    'Cancer': '♋',
    'Leo': '♌',
    'Virgo': '♍',
    'Libra': '♎',
    'Scorpio': '♏',
    'Sagittarius': '♐',
    'Capricorn': '♑',
    'Aquarius': '♒',
    'Pisces': '♓'
  };

  return symbols[sign] || '';
}

function capitalizeFirst(str) {
  return str.charAt(0).toUpperCase() + str.slice(1);
}

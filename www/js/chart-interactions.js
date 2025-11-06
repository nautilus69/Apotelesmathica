/**
 * Chart Interactions
 * Handles click events and tooltips for birth chart elements
 */

// Wait for Shiny to be ready
$(document).on('shiny:connected', function() {
  console.log('Shiny connected - initializing chart interactions');
});

// Initialize interactions when chart is rendered
$(document).on('shiny:value', function(event) {
  if (event.name.includes('chart_svg')) {
    initializeChartInteractions();
  }
});

/**
 * Initialize all chart interactions
 */
function initializeChartInteractions() {
  // Add click handlers to planets
  $('.planet-group').on('click', function(e) {
    e.stopPropagation();
    handlePlanetClick($(this));
  });

  // Add hover effects to planets
  $('.planet-group').on('mouseenter', function() {
    $(this).addClass('hovered');
    showTooltip($(this));
  }).on('mouseleave', function() {
    $(this).removeClass('hovered');
    hideTooltip();
  });

  // Add click handlers to zodiac segments
  $('.zodiac-segment').on('click', function(e) {
    e.stopPropagation();
    handleZodiacClick($(this));
  });

  // Add hover to zodiac segments
  $('.zodiac-segment').on('mouseenter', function() {
    $(this).addClass('hovered');
    showZodiacTooltip($(this));
  }).on('mouseleave', function() {
    $(this).removeClass('hovered');
    hideTooltip();
  });

  // Add hover to aspect lines
  $('.aspect-line').on('mouseenter', function() {
    $(this).addClass('hovered');
    showAspectTooltip($(this));
  }).on('mouseleave', function() {
    $(this).removeClass('hovered');
    hideTooltip();
  });

  // Add hover to house lines
  $('.house-line').on('mouseenter', function() {
    $(this).addClass('hovered');
  }).on('mouseleave', function() {
    $(this).removeClass('hovered');
  });

  console.log('Chart interactions initialized');
}

/**
 * Handle planet click
 */
function handlePlanetClick($element) {
  // Remove previous selection
  $('.planet-group').removeClass('selected');

  // Mark as selected
  $element.addClass('selected');

  // Get planet data
  const planetName = $element.data('planet');
  const longitude = $element.data('longitude');
  const sign = $element.data('sign');

  // Get planet description
  const description = getPlanetDescription(planetName);

  // Send to Shiny
  if (typeof Shiny !== 'undefined') {
    Shiny.setInputValue('info_panel-element_clicked', {
      name: planetName,
      type: 'Planet',
      details: `${longitude.toFixed(2)}° in ${sign}`,
      description: description,
      timestamp: new Date().getTime()
    });
  }

  console.log('Planet clicked:', planetName);
}

/**
 * Handle zodiac segment click
 */
function handleZodiacClick($element) {
  const sign = $element.data('sign');

  // Get sign description
  const description = getSignDescription(sign);

  // Send to Shiny
  if (typeof Shiny !== 'undefined') {
    Shiny.setInputValue('info_panel-element_clicked', {
      name: sign,
      type: 'Zodiac Sign',
      details: getSignElement(sign),
      description: description,
      timestamp: new Date().getTime()
    });
  }

  console.log('Zodiac clicked:', sign);
}

/**
 * Show tooltip for planet
 */
function showTooltip($element) {
  const planetName = $element.data('planet');
  const longitude = $element.data('longitude');
  const sign = $element.data('sign');

  const tooltipText = `${planetName}: ${longitude.toFixed(1)}° ${sign}`;

  // Create or update tooltip
  let $tooltip = $('#chart-tooltip');
  if ($tooltip.length === 0) {
    $tooltip = $('<div id="chart-tooltip" class="chart-tooltip"></div>');
    $('body').append($tooltip);
  }

  $tooltip.text(tooltipText).show();

  // Position tooltip near cursor
  $(document).on('mousemove.tooltip', function(e) {
    $tooltip.css({
      left: e.pageX + 15 + 'px',
      top: e.pageY + 15 + 'px'
    });
  });
}

/**
 * Show tooltip for zodiac sign
 */
function showZodiacTooltip($element) {
  const sign = $element.data('sign');
  const symbol = getZodiacSymbol(sign);

  const tooltipText = `${symbol} ${sign}`;

  let $tooltip = $('#chart-tooltip');
  if ($tooltip.length === 0) {
    $tooltip = $('<div id="chart-tooltip" class="chart-tooltip"></div>');
    $('body').append($tooltip);
  }

  $tooltip.html(tooltipText).show();

  $(document).on('mousemove.tooltip', function(e) {
    $tooltip.css({
      left: e.pageX + 15 + 'px',
      top: e.pageY + 15 + 'px'
    });
  });
}

/**
 * Show tooltip for aspect
 */
function showAspectTooltip($element) {
  const aspect = $element.data('aspect');

  const tooltipText = capitalizeFirst(aspect);

  let $tooltip = $('#chart-tooltip');
  if ($tooltip.length === 0) {
    $tooltip = $('<div id="chart-tooltip" class="chart-tooltip"></div>');
    $('body').append($tooltip);
  }

  $tooltip.text(tooltipText).show();

  $(document).on('mousemove.tooltip', function(e) {
    $tooltip.css({
      left: e.pageX + 15 + 'px',
      top: e.pageY + 15 + 'px'
    });
  });
}

/**
 * Hide tooltip
 */
function hideTooltip() {
  $('#chart-tooltip').hide();
  $(document).off('mousemove.tooltip');
}

/**
 * Get planet description
 */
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
    'Pluto': 'Pluto represents transformation, power, and regeneration.'
  };

  return descriptions[planet] || 'No description available.';
}

/**
 * Get sign description
 */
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

/**
 * Get sign element
 */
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

/**
 * Get zodiac symbol
 */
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

/**
 * Capitalize first letter
 */
function capitalizeFirst(str) {
  return str.charAt(0).toUpperCase() + str.slice(1);
}

// Touch event support for mobile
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

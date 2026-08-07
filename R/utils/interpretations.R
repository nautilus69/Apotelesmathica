# Interpretations Engine
# Astrological interpretation text for planet placements, rising signs,
# and aspect types. Interpretations are composed from per-planet themes
# and per-sign/per-house expressions so every combination reads as
# natural prose while remaining deterministic.
#
# Requires the %||% operator from R/utils/data_helpers.R.

# ---------------------------------------------------------------------------
# Internal lookup data
# ---------------------------------------------------------------------------

#' Planet theme data used to compose interpretations
#'
#' Each entry provides: noun (display name with article), domain (what the
#' planet governs, as a noun phrase) and area (a shorter facet of life).
.interpretation_planets <- list(
  "Sun" = list(
    noun = "The Sun",
    domain = "core identity and vital purpose",
    area = "self-expression"
  ),
  "Moon" = list(
    noun = "The Moon",
    domain = "emotional life and instinctive needs",
    area = "your inner world"
  ),
  "Mercury" = list(
    noun = "Mercury",
    domain = "thinking, speech, and curiosity",
    area = "communication"
  ),
  "Venus" = list(
    noun = "Venus",
    domain = "affection, taste, and the capacity for pleasure",
    area = "relating and attraction"
  ),
  "Mars" = list(
    noun = "Mars",
    domain = "drive, desire, and the will to act",
    area = "assertiveness"
  ),
  "Jupiter" = list(
    noun = "Jupiter",
    domain = "growth, optimism, and the search for meaning",
    area = "expansion"
  ),
  "Saturn" = list(
    noun = "Saturn",
    domain = "discipline, ambition, and the sense of duty",
    area = "long-term commitment"
  ),
  "Uranus" = list(
    noun = "Uranus",
    domain = "originality, independence, and the urge to break patterns",
    area = "individuality"
  ),
  "Neptune" = list(
    noun = "Neptune",
    domain = "imagination, compassion, and spiritual longing",
    area = "sensitivity"
  ),
  "Pluto" = list(
    noun = "Pluto",
    domain = "depth, intensity, and the power to transform",
    area = "regeneration"
  ),
  "North Node" = list(
    noun = "The North Node",
    domain = "the direction of growth and the qualities life asks you to develop",
    area = "your evolving path"
  ),
  "Lilith" = list(
    noun = "Lilith",
    domain = "raw instinct, untamed desire, and what refuses to be domesticated",
    area = "your unapologetic self"
  ),
  "Chiron" = list(
    noun = "Chiron",
    domain = "the deep wound that becomes a source of healing wisdom",
    area = "healing and mentorship"
  )
)

#' Sign expression data used to compose interpretations
#'
#' Each entry provides: trait (noun phrase with article), mode (gerund
#' phrase describing how the sign operates), keyword (single adjective)
#' and lesson (gerund phrase naming the sign's growth edge).
.interpretation_signs <- list(
  "Aries" = list(
    trait = "a bold, pioneering spirit",
    mode = "acting on instinct and leading from the front",
    keyword = "fiery",
    lesson = "learning patience and follow-through"
  ),
  "Taurus" = list(
    trait = "a steady, sensual persistence",
    mode = "building slowly and savoring what is tangible",
    keyword = "grounded",
    lesson = "welcoming change instead of resisting it"
  ),
  "Gemini" = list(
    trait = "a quick, curious versatility",
    mode = "gathering ideas and connecting people through words",
    keyword = "lively",
    lesson = "committing to depth over breadth"
  ),
  "Cancer" = list(
    trait = "a protective, feeling-first tenderness",
    mode = "responding to moods and caring for those nearby",
    keyword = "nurturing",
    lesson = "letting go of the past when it no longer serves"
  ),
  "Leo" = list(
    trait = "a warm, dramatic generosity",
    mode = "performing wholeheartedly and seeking honest recognition",
    keyword = "radiant",
    lesson = "sharing the spotlight gracefully"
  ),
  "Virgo" = list(
    trait = "a precise, service-minded discernment",
    mode = "refining details and quietly improving whatever is at hand",
    keyword = "meticulous",
    lesson = "accepting imperfection in self and others"
  ),
  "Libra" = list(
    trait = "a graceful, diplomatic charm",
    mode = "weighing every side and seeking fairness in relationships",
    keyword = "harmonizing",
    lesson = "making decisions without endless deliberation"
  ),
  "Scorpio" = list(
    trait = "a penetrating, all-or-nothing intensity",
    mode = "probing beneath surfaces and guarding what is private",
    keyword = "magnetic",
    lesson = "trusting others enough to release control"
  ),
  "Sagittarius" = list(
    trait = "an adventurous, truth-seeking enthusiasm",
    mode = "aiming for far horizons and speaking with blunt honesty",
    keyword = "expansive",
    lesson = "honoring the details as much as the big picture"
  ),
  "Capricorn" = list(
    trait = "a disciplined, ambitious realism",
    mode = "climbing steadily toward long-range goals",
    keyword = "earthy",
    lesson = "allowing warmth and rest alongside achievement"
  ),
  "Aquarius" = list(
    trait = "an inventive, independent originality",
    mode = "questioning conventions and thinking for the collective",
    keyword = "electric",
    lesson = "staying emotionally present rather than detached"
  ),
  "Pisces" = list(
    trait = "a dreamy, boundlessly compassionate imagination",
    mode = "flowing with intuition and dissolving hard boundaries",
    keyword = "mystical",
    lesson = "keeping healthy limits amid all that empathy"
  )
)

#' House domain data used to compose interpretations
#'
#' Each entry provides: label (ordinal), realm (the house's subject
#' matter) and arena (the lived experience the house governs).
.interpretation_houses <- list(
  "1" = list(
    label = "1st",
    realm = "matters of self-image, appearance, and personal initiative",
    arena = "how you present yourself and begin new things"
  ),
  "2" = list(
    label = "2nd",
    realm = "questions of money, possessions, and self-worth",
    arena = "what you value and how you build security"
  ),
  "3" = list(
    label = "3rd",
    realm = "communication, learning, and everyday connections",
    arena = "how you think, speak, and exchange ideas"
  ),
  "4" = list(
    label = "4th",
    realm = "home, family, and emotional roots",
    arena = "your private life and sense of belonging"
  ),
  "5" = list(
    label = "5th",
    realm = "creativity, romance, and playful self-expression",
    arena = "how you create, love, and take joyful risks"
  ),
  "6" = list(
    label = "6th",
    realm = "work, health, and daily routines",
    arena = "how you serve, organize, and care for the body"
  ),
  "7" = list(
    label = "7th",
    realm = "partnership, marriage, and one-to-one relationships",
    arena = "how you commit and cooperate with others"
  ),
  "8" = list(
    label = "8th",
    realm = "shared resources, intimacy, and transformation",
    arena = "how you merge with others and handle deep change"
  ),
  "9" = list(
    label = "9th",
    realm = "philosophy, travel, and higher learning",
    arena = "how you search for meaning and broaden horizons"
  ),
  "10" = list(
    label = "10th",
    realm = "career, reputation, and public standing",
    arena = "how you build achievement and are seen by the world"
  ),
  "11" = list(
    label = "11th",
    realm = "friendship, groups, and long-term hopes",
    arena = "how you collaborate and imagine the future"
  ),
  "12" = list(
    label = "12th",
    realm = "solitude, spirituality, and the unconscious",
    arena = "how you retreat, heal, and connect with the unseen"
  )
)

#' Rising sign (Ascendant) interpretations
.interpretation_rising <- list(
  "Aries" = paste(
    "With Aries rising, you meet the world head-on, radiating directness and an eagerness to get things moving.",
    "First impressions of you tend to involve energy, candor, and a hint of impatience.",
    "Life keeps inviting you to temper that fearless charge with a little strategic pause."
  ),
  "Taurus" = paste(
    "Taurus rising lends you a calm, unhurried presence that others find reassuring.",
    "You approach new situations deliberately, preferring to settle in and build rather than rush.",
    "People often read you as dependable and quietly sensual, someone who values comfort and consistency."
  ),
  "Gemini" = paste(
    "A Gemini Ascendant gives you a bright, talkative, endlessly curious front.",
    "You tend to greet the world with questions, wit, and restless mental energy, sampling many interests at once.",
    "Others experience you as youthful and adaptable, though sometimes hard to pin down."
  ),
  "Cancer" = paste(
    "Cancer rising wraps your personality in a gentle, receptive shell.",
    "You feel your way into new environments, protecting yourself until trust is established.",
    "Once comfortable, you come across as warmly nurturing, and people instinctively bring you their troubles."
  ),
  "Leo" = paste(
    "Leo on the Ascendant gives you natural stage presence; you enter a room and warmth follows.",
    "Your instinct is to lead with generosity, style, and visible confidence.",
    "The lifelong art is letting that radiance shine without needing constant applause to sustain it."
  ),
  "Virgo" = paste(
    "With Virgo rising, you approach life observantly, noticing details others miss and quietly assessing before you engage.",
    "You present as modest, capable, and helpful, often more polished than you give yourself credit for.",
    "Learning to relax your self-critique softens the whole picture."
  ),
  "Libra" = paste(
    "Libra rising gives you an approachable, gracious manner that puts people quickly at ease.",
    "You instinctively seek balance in your surroundings and fairness in your dealings.",
    "Charm comes easily; the deeper work is voicing your own preferences as clearly as you accommodate everyone else's."
  ),
  "Scorpio" = paste(
    "Scorpio on the Ascendant lends you an intense, watchful presence that others sense before you say a word.",
    "You reveal yourself in layers, testing loyalty before offering trust.",
    "Behind the reserve is a formidable will and an ability to see straight through pretense."
  ),
  "Sagittarius" = paste(
    "Sagittarius rising sends you into the world with optimism, humor, and an appetite for the far horizon.",
    "You greet strangers like future friends and treat every setback as a story worth telling.",
    "Your candor is refreshing, though it occasionally lands harder than you intend."
  ),
  "Capricorn" = paste(
    "With Capricorn rising, you carry yourself with composure and quiet authority, often seeming older or steadier than your years.",
    "You approach life as something to be mastered through patience and effort.",
    "Beneath the reserve is a dry wit and a deep loyalty that time reveals."
  ),
  "Aquarius" = paste(
    "Aquarius on the Ascendant gives you an original, slightly unconventional presence.",
    "You meet the world as an observer and a friend to many, valuing ideas and independence over convention.",
    "People remember you as the one who saw the situation differently and said so."
  ),
  "Pisces" = paste(
    "Pisces rising softens your whole demeanor, giving you a dreamy, empathetic, hard-to-categorize quality.",
    "You absorb the atmosphere of any room you enter and adapt almost invisibly to it.",
    "Others confide in you easily, sensing the compassion behind your changeable surface."
  )
)

#' Aspect type interpretations
.interpretation_aspects <- list(
  "Conjunction" = paste(
    "A conjunction fuses two planets into a single, concentrated expression.",
    "Their energies blend so completely that neither operates independently; the pairing acts like one amplified force in the chart.",
    "Whether that fusion feels empowering or overwhelming depends on how compatible the planets involved are."
  ),
  "Opposition" = paste(
    "An opposition places two planets face to face across the chart, creating a push-pull dynamic between competing needs.",
    "It often plays out through relationships, where one side of the polarity is projected onto other people.",
    "The gift of the opposition is perspective: integrating both ends produces balance that neither planet achieves alone."
  ),
  "Trine" = paste(
    "A trine links planets in the same element, letting their energies flow together with easy, natural talent.",
    "Whatever these planets govern tends to come effortlessly, almost taken for granted.",
    "The only caution is complacency; a trine's gifts deepen when they are consciously exercised rather than passively enjoyed."
  ),
  "Square" = paste(
    "A square sets two planets at cross purposes, generating friction that demands action.",
    "The tension can feel like a recurring obstacle, but it is also the chart's most reliable engine of growth.",
    "People who work their squares consciously often turn that inner conflict into their greatest accomplishments."
  ),
  "Sextile" = paste(
    "A sextile joins planets in compatible elements, offering opportunity rather than guarantee.",
    "The energies cooperate willingly, but a sextile rewards initiative: its potential opens when you actively reach for it.",
    "Think of it as a friendly door that still needs to be walked through."
  ),
  "Quincunx" = paste(
    "A quincunx (or inconjunct) connects two planets that share no element, mode, or polarity, so their agendas never quite align.",
    "It produces a subtle, nagging sense that something needs constant adjustment.",
    "The remedy is not resolution but flexibility, learning to serve both planets in alternation rather than forcing them together."
  ),
  "Semisextile" = paste(
    "A semisextile links neighboring signs, blending energies that sit side by side yet differ in element and mode.",
    "It creates mild, growth-oriented friction, like adjacent rooms whose doors occasionally stick.",
    "Small conscious adjustments let each planet borrow usefully from the other's style."
  ),
  "Semisquare" = paste(
    "A semisquare is a minor aspect of internal irritation, half the arc of a square.",
    "It shows up as a low-grade friction or restlessness that prods you toward action before problems become entrenched.",
    "Handled attentively, it works like an early-warning system for the themes the two planets share."
  ),
  "Sesquiquadrate" = paste(
    "A sesquiquadrate carries square-like tension that tends to erupt indirectly, often through circumstances that feel imposed from outside.",
    "It asks for the same conscious effort as a square, but the trigger points are less obvious.",
    "Noticing where the pressure actually originates is most of the work."
  ),
  "Quintile" = paste(
    "A quintile is a minor aspect of creative talent, linking two planets through the geometry of the five-pointed star.",
    "It suggests a distinctive gift or stylistic signature in the areas the planets rule, often expressed through craft, pattern, or play.",
    "Its potential surfaces most clearly when you make something with it."
  ),
  "Septile" = paste(
    "A septile is a subtle, seventh-harmonic aspect traditionally associated with fate, inspiration, and moments of uncanny timing.",
    "Its influence is felt in flashes rather than steady patterns, lending the planets involved an almost otherworldly undertone.",
    "Many people experience septiles as a quiet sense of calling connected to those planetary themes."
  )
)

# ---------------------------------------------------------------------------
# Public lookup functions
# ---------------------------------------------------------------------------

#' Check a lookup key is a single non-missing character string
#'
#' @param key Candidate key
#'
#' @return TRUE if usable as a list name lookup
.is_valid_key <- function(key) {
  length(key) == 1 && !is.na(key) && (is.character(key) || is.numeric(key))
}

#' Get interpretation for a planet in a zodiac sign
#'
#' Composes a 2-3 sentence interpretation from planet themes and sign
#' expressions. Covers the 10 classic planets across all 12 signs.
#'
#' @param planet Planet name (e.g. "Sun")
#' @param sign Zodiac sign name (e.g. "Aries")
#'
#' @return Interpretation string, or a fallback message for unknown keys
get_planet_in_sign_interpretation <- function(planet, sign) {

  fallback <- "No interpretation is available for this placement."
  if (!.is_valid_key(planet) || !.is_valid_key(sign)) return(fallback)

  p <- .interpretation_planets[[as.character(planet)]] %||% NULL
  s <- .interpretation_signs[[as.character(sign)]] %||% NULL
  if (is.null(p) || is.null(s)) return(fallback)

  noun_lower <- sub("^The ", "the ", p$noun)
  mode_cap <- paste0(toupper(substring(s$mode, 1, 1)), substring(s$mode, 2))

  # Rotate sentence structure by placement so the prose varies naturally
  pi_idx <- match(planet, names(.interpretation_planets))
  si_idx <- match(sign, names(.interpretation_signs))
  variant <- ((pi_idx + si_idx) %% 4) + 1

  text <- switch(variant,
    sprintf(
      "%s in %s colors %s with %s. Here, %s leans toward %s, giving this side of life a distinctly %s undertone.",
      p$noun, sign, p$domain, s$trait, p$area, s$mode, s$keyword
    ),
    sprintf(
      "With %s in %s, %s takes on %s. %s comes naturally to this placement, though its real maturity lies in %s.",
      noun_lower, sign, p$domain, s$trait, mode_cap, s$lesson
    ),
    sprintf(
      "Placed in %s, %s expresses %s by %s. That lends %s to %s, and the deepest growth here comes from %s.",
      sign, noun_lower, p$domain, s$mode, s$trait, p$area, s$lesson
    ),
    sprintf(
      "%s lends %s a %s cast, so %s is shaped by %s. In time, %s helps this placement find its balance.",
      sign, noun_lower, s$keyword, p$domain, s$trait, s$lesson
    )
  )

  return(text %||% fallback)
}

#' Get interpretation for a planet in a house
#'
#' Composes a 1-2 sentence interpretation from planet themes and house
#' domains. Covers the 10 classic planets across all 12 houses.
#'
#' @param planet Planet name (e.g. "Sun")
#' @param house House number (1-12)
#'
#' @return Interpretation string, or a fallback message for unknown keys
get_planet_in_house_interpretation <- function(planet, house) {

  fallback <- "No interpretation is available for this house placement."
  if (!.is_valid_key(planet) || !.is_valid_key(house)) return(fallback)

  p <- .interpretation_planets[[as.character(planet)]] %||% NULL
  h <- .interpretation_houses[[as.character(as.integer(house))]] %||% NULL
  if (is.null(p) || is.null(h)) return(fallback)

  noun_lower <- sub("^The ", "the ", p$noun)
  arena_cap <- paste0(toupper(substring(h$arena, 1, 1)), substring(h$arena, 2))

  pi_idx <- match(planet, names(.interpretation_planets))
  hi_idx <- as.integer(house)
  variant <- ((pi_idx + hi_idx) %% 3) + 1

  text <- switch(variant,
    sprintf(
      "%s in the %s house directs %s toward %s. %s becomes a daily arena for this planet's energy.",
      p$noun, h$label, p$domain, h$realm, arena_cap
    ),
    sprintf(
      "In the %s house, %s brings %s into %s, coloring %s in the process.",
      h$label, noun_lower, p$domain, h$realm, h$arena
    ),
    sprintf(
      "The %s house gives %s a home in %s, so %s shapes %s in a lasting way.",
      h$label, noun_lower, h$realm, p$domain, h$arena
    )
  )

  return(text %||% fallback)
}

#' Get interpretation for a rising sign (Ascendant)
#'
#' @param sign Zodiac sign name on the Ascendant
#'
#' @return Interpretation string, or a fallback message for unknown keys
get_rising_sign_interpretation <- function(sign) {

  fallback <- "No rising sign interpretation is available."
  if (!.is_valid_key(sign)) return(fallback)

  return(.interpretation_rising[[as.character(sign)]] %||% fallback)
}

#' Get interpretation for an aspect type
#'
#' Explains the general meaning of an aspect type (major and minor).
#'
#' @param aspect_type Aspect name (e.g. "Trine"); case-insensitive
#'
#' @return Interpretation paragraph, or a fallback message for unknown keys
get_aspect_interpretation <- function(aspect_type) {

  fallback <- "No interpretation is available for this aspect type."
  if (!.is_valid_key(aspect_type)) return(fallback)

  key <- as.character(aspect_type)
  # Normalize case: "trine" -> "Trine"
  key <- paste0(toupper(substring(key, 1, 1)), tolower(substring(key, 2)))

  return(.interpretation_aspects[[key]] %||% fallback)
}

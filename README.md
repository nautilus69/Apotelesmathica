# ✨ Apotelesmathica

A modular Shiny application for calculating and visualizing astrological birth charts with interactive features and precise astronomical calculations.

## 📋 Phase 1 Features

- **Interactive Birth Chart Visualization**: Click on planets and zodiac signs to see detailed information
- **Precise Astronomical Calculations**: Self-contained pure-R ephemeris (public-domain algorithms, ~1-2 arcmin accuracy, no external data files)
- **Responsive Design**: Works seamlessly on desktop, tablet, and mobile devices
- **Modular Architecture**: Clean separation of concerns for easy maintenance and extensibility
- **Accounts & Saved Charts**: Register an account and save charts to a local SQLite database for later retrieval
- **Cached Geocoding**: Geocoding and timezone lookups are cached per process (memoise), so repeated identical location queries do not re-hit the OpenStreetMap API

## 🏗️ Architecture

```
Apotelesmathica/
├── app.R                          # Main Shiny app entry point
├── R/
│   ├── modules/                   # Shiny modules
│   │   ├── mod_input_form.R       # Birth information input form
│   │   ├── mod_chart_display.R    # Interactive chart visualization
│   │   └── mod_info_panel.R       # Information display panel
│   ├── calculations/              # Astronomical calculations
│   │   ├── ephemeris.R            # Pure-R planetary theory (public domain)
│   │   ├── astronomical_calc.R    # Planetary position calculations
│   │   ├── house_system.R         # Astrological house calculations
│   │   └── coordinates.R          # Location & timezone utilities
│   ├── visualization/             # Chart generation
│   │   ├── chart_generator.R      # Chart data structure
│   │   └── svg_builder.R          # SVG chart construction
│   └── utils/                     # Utilities
│       ├── validation.R           # Input validation
│       └── data_helpers.R         # Helper functions
├── www/                           # Static assets
│   ├── js/
│   │   └── chart-interactions.js  # Interactive chart behaviors
│   └── css/
│       ├── main.css               # Global styles
│       └── chart.css              # Chart-specific styles
└── tests/                         # Unit tests
```

## 🚀 Installation

### Prerequisites

- R >= 4.0.0
- RStudio (recommended)

### Required R Packages

Install all required packages:

```r
install.packages(c(
  "shiny",
  "bslib",
  "htmltools",
  "jsonlite",
  "lutz",
  "tidygeocoder",
  "dplyr",
  "glue",
  "shinyjs"
))
```

### Ephemeris

Planetary positions and house cusps are computed by a self-contained
pure-R ephemeris (`R/calculations/ephemeris.R`) based on public-domain
algorithms (Van Flandern & Pulkkinen / Schlyter). No external ephemeris
data files or astronomy packages are required. Accuracy is ~1-2 arcmin
for planets and ~3 arcmin for the Moon (valid roughly 1900-2100), well
below the 0.1° display granularity.

## 📱 Running the App

### Local Development

```r
# Clone the repository
git clone https://github.com/yourusername/Apotelesmathica.git
cd Apotelesmathica

# Open R or RStudio and run:
shiny::runApp()
```

The app will be available at `http://localhost:XXXX` (port will be shown in console).

### Deployment

#### Shinyapps.io

```r
# Install rsconnect
install.packages("rsconnect")

# Configure your account (first time only)
rsconnect::setAccountInfo(
  name = "your-account",
  token = "your-token",
  secret = "your-secret"
)

# Deploy
rsconnect::deployApp()
```

#### Docker

A `Dockerfile` is included at the repository root. It uses a lean
`rocker/r-ver:4.5.1` base (no shiny-server), installs the package
Imports from `DESCRIPTION`, and serves the app with `shiny::runApp()`
on port 3838.

Build the image:

```bash
docker build -t apotelesmathica .
```

Run it with a persistent volume for `/data` (this is where the SQLite
database holding user accounts and saved charts lives — the path is
controlled by the `APOTELESMATHICA_DB` environment variable, which
defaults to `/data/apotelesmathica.sqlite` in the image):

```bash
docker run -d \
  --name apotelesmathica \
  -p 3838:3838 \
  -v apotelesmathica-data:/data \
  apotelesmathica
```

The app is then available at `http://localhost:3838`. Without the
volume, accounts and saved charts are lost when the container is
removed.

Note: geocoding and timezone lookups are cached per R process
(in-memory via memoise), so the cache is empty after each container
restart and is not shared between containers.

## 🎯 Usage

### Basic Usage

1. **Enter Birth Information**:
   - Birth date
   - Birth time (HH:MM format)
   - Location (city/address or coordinates)

2. **Click "Calculate Birth Chart"**

3. **Explore the Chart**:
   - Click on planets to see their positions and meanings
   - Click on zodiac signs to learn about them
   - Hover over elements for quick tooltips
   - View chart summary in the info panel

### Location Input

Two methods are available:

#### City/Address
```
Examples:
- New York, USA
- London, UK
- Tokyo, Japan
- Paris, France
```

#### Coordinates
```
Examples:
- Latitude: 40.7128, Longitude: -74.0060 (New York)
- Latitude: 51.5074, Longitude: -0.1278 (London)
```

## 🧪 Testing

```r
# Install testthat
install.packages("testthat")

# Run tests
testthat::test_dir("tests")
```

## 📐 Module System

### Creating a New Module

```r
# UI Function
myModuleUI <- function(id) {
  ns <- NS(id)
  tagList(
    # Your UI elements
  )
}

# Server Function
myModuleServer <- function(id, reactive_input) {
  moduleServer(id, function(input, output, session) {
    # Your server logic
  })
}
```

### Using a Module

```r
# In app.R UI
myModuleUI("module_id")

# In app.R server
myModuleServer("module_id", some_reactive)
```

## 🎨 Customization

### Modifying Theme

Edit `app.R`:

```r
theme = bs_theme(
  version = 5,
  preset = "shiny",
  primary = "#4A5899",    # Change primary color
  secondary = "#7C6A8A",  # Change secondary color
  # ... other theme options
)
```

### Changing House System

Edit `R/calculations/house_system.R`:

```r
# Available systems: "P" (Placidus), "K" (Koch),
# "O" (Porphyrius), "R" (Regiomontanus), etc.
calculate_houses_system(jd, lat, lon, house_system = "K")
```

### Adding New Planets

Edit `R/calculations/astronomical_calc.R`:

```r
planet_ids <- list(
  # ... existing planets
  NorthNode = 10,  # Add new planet
  Chiron = 15
)
```

## 🔧 Troubleshooting

### Common Issues

**Issue**: "Error: geocoding failed"
- **Solution**: Check internet connection or switch to coordinate input method

**Issue**: Positions look wrong for very old dates
- **Solution**: The built-in ephemeris is optimized for roughly 1900-2100. Outside that range accuracy degrades gradually.

**Issue**: Chart not displaying
- **Solution**: Check browser console for JavaScript errors, ensure modern browser

**Issue**: Timezone detection fails
- **Solution**: The app will default to UTC. Manually check timezone for accuracy.

### Browser Compatibility

- ✅ Chrome/Edge (recommended)
- ✅ Firefox
- ✅ Safari
- ⚠️ Internet Explorer (not supported)

## 📱 Mobile Support

The app is fully responsive and optimized for:
- 📱 Smartphones (iOS/Android)
- 📱 Tablets
- 💻 Desktop

Touch gestures are supported for interactive elements.

## 🛣️ Roadmap

### Phase 2 (Planned)
- [ ] Planetary transits
- [ ] Progressions
- [ ] Synastry (relationship compatibility)
- [ ] Export chart as PDF/PNG
- [ ] Chart interpretations

### Phase 3 (Future)
- [ ] User accounts and saved charts
- [ ] Multiple house systems selection
- [ ] Asteroids and additional points
- [ ] Advanced aspects (quintile, septile, etc.)
- [ ] Chart comparison tools

## 🤝 Contributing

Contributions are welcome! Please:

1. Fork the repository
2. Create a feature branch (`git checkout -b feature/AmazingFeature`)
3. Commit your changes (`git commit -m 'Add some AmazingFeature'`)
4. Push to the branch (`git push origin feature/AmazingFeature`)
5. Open a Pull Request

### Code Style

- Follow tidyverse style guide for R code
- Use meaningful variable names
- Comment complex logic
- Write tests for new features

## 📄 License

This project is licensed under the MIT License - see the [LICENSE](LICENSE) file for details.

## 🙏 Acknowledgments

- **Van Flandern & Pulkkinen / Paul Schlyter**: Public-domain planetary position algorithms
- **OpenStreetMap**: Geocoding services
- **Shiny**: Reactive web framework
- **Bootstrap 5**: UI components

## 📞 Support

- **Issues**: [GitHub Issues](https://github.com/yourusername/Apotelesmathica/issues)
- **Discussions**: [GitHub Discussions](https://github.com/yourusername/Apotelesmathica/discussions)

## 📚 Resources

### Astrology
- [Astro.com](https://www.astro.com) - Reference for calculations
- [Paul Schlyter, "How to compute planetary positions"](https://stjarnhimlen.se/comp/ppcomp.html)

### Development
- [Shiny Documentation](https://shiny.rstudio.com/)
- [bslib Documentation](https://rstudio.github.io/bslib/)
- [Engineering Production-Grade Shiny Apps](https://engineering-shiny.org/)

---

Built with ❤️ using R and Shiny

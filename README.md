# ✨ Apotelesmathica

A modular Shiny application for calculating and visualizing astrological birth charts with interactive features and precise astronomical calculations.

## 📋 Phase 1 Features

- **Interactive Birth Chart Visualization**: Click on planets and zodiac signs to see detailed information
- **Scrollable Chart Display**: User-friendly scrollable containers with custom styled scrollbars
- **Precise Astronomical Calculations**: Uses Swiss Ephemeris for accurate planetary positions
- **Responsive Design**: Works seamlessly on desktop, tablet, and mobile devices
- **Modular Architecture**: Clean separation of concerns for easy maintenance and extensibility
- **Pre-filled Defaults**: Berlin (August 8, 1988, 8:00 PM) as sample birth data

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

### Automatic Setup with renv (Recommended)

The project uses `renv` for automatic package management. Simply run:

```r
# Clone the repository
git clone https://github.com/yourusername/Apotelesmathica.git
cd Apotelesmathica

# Open R or RStudio
# renv will automatically activate when you open the project

# Install all dependencies from renv.lock
renv::restore()

# Or run the setup script
source("setup_renv.R")
```

This will automatically install all required packages with correct versions.

### Manual Package Installation

If you prefer manual installation:

```r
install.packages(c(
  "shiny",
  "bslib",
  "htmltools",
  "jsonlite",
  "swephR",
  "lutz",
  "tidygeocoder",
  "dplyr",
  "glue",
  "shinyjs",
  "lubridate"
))
```

### Swiss Ephemeris Setup

The `swephR` package requires Swiss Ephemeris data files:

```r
# Install swephR
install.packages("swephR")

# The package will download necessary ephemeris files automatically
# on first use, or you can manually download them from:
# https://www.astro.com/ftp/swisseph/
```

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

```dockerfile
# Dockerfile (to be created)
FROM rocker/shiny:latest

RUN R -e "install.packages(c('shiny', 'bslib', 'swephR', ...))"

COPY . /srv/shiny-server/apotelesmathica/
EXPOSE 3838

CMD ["/usr/bin/shiny-server"]
```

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

**Issue**: "swephR package not found"
- **Solution**: `install.packages("swephR")`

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

- **Swiss Ephemeris**: Precise astronomical calculations
- **OpenStreetMap**: Geocoding services
- **Shiny**: Reactive web framework
- **Bootstrap 5**: UI components

## 📞 Support

- **Issues**: [GitHub Issues](https://github.com/yourusername/Apotelesmathica/issues)
- **Discussions**: [GitHub Discussions](https://github.com/yourusername/Apotelesmathica/discussions)

## 📚 Resources

### Astrology
- [Astro.com](https://www.astro.com) - Reference for calculations
- [Swiss Ephemeris Documentation](https://www.astro.com/swisseph/)

### Development
- [Shiny Documentation](https://shiny.rstudio.com/)
- [bslib Documentation](https://rstudio.github.io/bslib/)
- [Engineering Production-Grade Shiny Apps](https://engineering-shiny.org/)

---

Built with ❤️ using R and Shiny

library(shiny)
library(bslib)
library(plotly)

css <- "
/* Futuristic Tropical-Aurora Animated Background (Morphs with Weather Mood) */
:root {
  --accent-1: #00b4d8;
  --accent-2: #06d6a0;
  --accent-3: #ff9f1c;
  --deep: #072138;
}

body {
  background: linear-gradient(125deg, #d8f3ff 0%, #e4fbf2 32%, #fff4dc 68%, #e2e8ff 100%);
  background-size: 300% 300%;
  animation: skyShift 18s ease infinite;
  min-height: 100vh;
  color: #102a43;
  transition: background 0.8s ease;
}

/* Variable-Driven Weather-Mood Skins */
body.theme-Tair_C {
  background: linear-gradient(125deg, #fff0eb 0%, #ffe5d9 35%, #fff6e0 70%, #ffd6a5 100%);
  background-size: 300% 300%;
}
body.theme-Wind_ms {
  background: linear-gradient(125deg, #d8f3ff 0%, #e0fbfc 35%, #eafaf1 70%, #caf0f8 100%);
  background-size: 300% 300%;
}
body.theme-Qair_gkg {
  background: linear-gradient(125deg, #e8edff 0%, #e0f7fa 35%, #f3e8ff 70%, #dbeafe 100%);
  background-size: 300% 300%;
}

body::before, body::after {
  content: '';
  position: fixed;
  border-radius: 50%;
  filter: blur(80px);
  opacity: 0.42;
  z-index: -1;
  pointer-events: none;
  transition: background 0.8s ease;
}
body::before {
  width: 460px; height: 460px;
  background: radial-gradient(circle, #00b4d8, #48cae4);
  top: -100px; left: -90px;
  animation: floatBlob 14s ease-in-out infinite alternate;
}
body::after {
  width: 420px; height: 420px;
  background: radial-gradient(circle, #ff9f1c, #06d6a0);
  bottom: -100px; right: -80px;
  animation: floatBlob 16s ease-in-out infinite alternate-reverse;
}
body.theme-Tair_C::before { background: radial-gradient(circle, #ff6b6b, #ff9f1c); }
body.theme-Tair_C::after  { background: radial-gradient(circle, #f4a261, #ffd166); }
body.theme-Qair_gkg::before { background: radial-gradient(circle, #4361ee, #7209b7); }
body.theme-Qair_gkg::after  { background: radial-gradient(circle, #06d6a0, #4cc9f0); }

@keyframes skyShift {
  0%   { background-position: 0% 50%; }
  50%  { background-position: 100% 50%; }
  100% { background-position: 0% 50%; }
}
@keyframes floatBlob {
  from { transform: translate(0, 0) scale(1); }
  to   { transform: translate(65px, 45px) scale(1.14); }
}
@keyframes pulseDot {
  0%, 100% { transform: scale(1); opacity: 1; }
  50%      { transform: scale(1.35); opacity: 0.65; }
}

/* Futuristic Glowing Sidebar Border */
.bslib-sidebar-layout > .sidebar {
  background: rgba(255, 255, 255, 0.90) !important;
  backdrop-filter: blur(18px);
  border-right: 4px solid transparent !important;
  border-image: linear-gradient(180deg, #00b4d8, #06d6a0, #ff9f1c, #7209b7) 1 !important;
  box-shadow: 6px 0 28px rgba(0, 180, 216, 0.14);
}
.sb-header {
  display: flex;
  align-items: center;
  justify-content: space-between;
  padding: 10px 14px;
  margin-bottom: 12px;
  border-radius: 14px;
  background: linear-gradient(120deg, #072138, #087e8b);
  color: #fff;
  font-family: 'Fredoka', sans-serif;
  font-size: 1.04rem;
  box-shadow: 0 6px 18px rgba(7, 33, 56, 0.22);
}
.live-dot {
  width: 9px; height: 9px;
  border-radius: 50%;
  background: #06d6a0;
  box-shadow: 0 0 10px #06d6a0;
  animation: pulseDot 1.8s infinite;
}

/* Monthly Explorer Box inside the Left Sidebar */
.sb-month-box {
  margin-top: 10px;
  padding: 10px 12px;
  border-radius: 14px;
  border: 1.5px solid rgba(0, 180, 216, 0.35);
  background: linear-gradient(135deg, rgba(0,180,216,0.06), rgba(6,214,160,0.08));
}
.sb-month-title {
  font-family: 'Fredoka', sans-serif;
  font-size: 0.88rem;
  color: #072138;
  margin-bottom: 6px;
}

/* Hero Banner */
.hero {
  position: relative;
  overflow: hidden;
  border-radius: 26px;
  padding: 26px 34px;
  color: #fff;
  background: linear-gradient(120deg, #072138, #087e8b, #06d6a0, #4361ee);
  background-size: 320% 100%;
  animation: skyShift 12s ease infinite;
  border: 2px solid rgba(255, 255, 255, 0.45);
  box-shadow: 0 14px 36px rgba(7, 33, 56, 0.24);
  margin-bottom: 12px;
}
.hero h1 {
  font-family: 'Fredoka', sans-serif;
  margin: 0;
  font-size: 2.25rem;
  letter-spacing: 0.4px;
  text-shadow: 0 3px 12px rgba(0,0,0,0.22);
}
.hero p { margin: 6px 0 0; opacity: 0.95; font-size: 1.02rem; }
.mood-pill {
  display: inline-block;
  margin-top: 12px;
  padding: 5px 15px;
  border-radius: 999px;
  background: rgba(255,255,255,0.22);
  border: 1px solid rgba(255,255,255,0.45);
  backdrop-filter: blur(8px);
  font-size: 0.85rem;
  font-weight: 700;
}
.sky   { position: absolute; top: 10px; left: -80px; font-size: 2.2rem; animation: drift 19s linear infinite; opacity: 0.85; }
.sky2  { position: absolute; bottom: 12px; left: -120px; font-size: 1.7rem; animation: drift 26s linear infinite 4s; opacity: 0.72; }
.sun   { position: absolute; right: 28px; top: 18px; font-size: 3.4rem; animation: spin 22s linear infinite; }
.wave  { position: absolute; right: 112px; bottom: 12px; font-size: 1.9rem; animation: bob 3s ease-in-out infinite; }
@keyframes drift { to { left: 108%; } }
@keyframes spin  { to { transform: rotate(360deg); } }
@keyframes bob   { 0%, 100% { transform: translateY(0); } 50% { transform: translateY(-7px); } }

/* Static Live Climate Pulse Bar (no scrolling) */
.pulse-ticker {
  border-radius: 16px;
  padding: 10px 18px;
  margin-bottom: 16px;
  background: rgba(7, 33, 56, 0.88);
  color: #e0fbfc;
  font-size: 0.87rem;
  font-weight: 600;
  letter-spacing: 0.2px;
  text-align: center;
  line-height: 1.5;
  border: 1.5px solid rgba(6, 214, 160, 0.55);
  box-shadow: 0 6px 18px rgba(7, 33, 56, 0.14);
}

/* Glassmorphism Cards with Subtle Colored Borders */
.card {
  border: 1.5px solid rgba(0, 180, 216, 0.25);
  border-top: 3px solid var(--accent-1);
  border-radius: 20px;
  background: rgba(255, 255, 255, 0.87);
  backdrop-filter: blur(14px);
  box-shadow: 0 8px 24px rgba(7, 33, 56, 0.08);
  transition: transform 0.24s ease, box-shadow 0.24s ease, border-color 0.24s ease;
}
.card:hover {
  transform: translateY(-4px);
  border-color: rgba(6, 214, 160, 0.65);
  box-shadow: 0 16px 32px rgba(0, 180, 216, 0.16);
}
.card-header {
  font-family: 'Fredoka', sans-serif;
  font-weight: 500;
  color: #072138;
  background: transparent;
  border-bottom: 1px solid rgba(8, 126, 139, 0.12);
}

/* Vibrant Futuristic KPI Value Boxes */
.vb {
  border-radius: 20px;
  color: #fff !important;
  border: 1.5px solid rgba(255,255,255,0.45) !important;
  transition: transform 0.25s ease, box-shadow 0.25s ease;
  box-shadow: 0 10px 24px rgba(7, 33, 56, 0.16);
}
.vb:hover { transform: translateY(-5px) scale(1.02); box-shadow: 0 18px 30px rgba(7, 33, 56, 0.24); }
.v1 { background: linear-gradient(135deg, #0096c7, #06d6a0) !important; }
.v2 { background: linear-gradient(135deg, #072138, #00b4d8) !important; }
.v3 { background: linear-gradient(135deg, #ff595e, #ff9f1c) !important; }
.v4 { background: linear-gradient(135deg, #5e548e, #9f86c0) !important; }

/* Glowing Active Navigation Tab */
.nav-underline .nav-link {
  border-radius: 12px 12px 0 0;
  padding: 8px 14px;
  transition: all 0.2s ease;
}
.nav-underline .nav-link.active {
  font-weight: 700;
  color: #087e8b !important;
  background: rgba(0, 180, 216, 0.10);
  border-bottom: 3px solid #06d6a0 !important;
}

.insight-banner {
  background: linear-gradient(90deg, rgba(0,180,216,0.10), rgba(6,214,160,0.12));
  border-left: 5px solid #00b4d8;
  border-radius: 14px;
  padding: 12px 16px;
  margin-bottom: 14px;
  font-size: 0.94rem;
}

@media (prefers-reduced-motion: reduce) {
  *, *::before, *::after { animation: none !important; transition: none !important; }
}
"

js_mood <- "
Shiny.addCustomMessageHandler('setMood', function(cls) {
  document.body.classList.remove('theme-Tair_C', 'theme-Wind_ms', 'theme-Qair_gkg');
  document.body.classList.add(cls);
});
"

box <- function(title, id, icon, cls) {
  value_box(
    title, textOutput(id),
    showcase = span(icon, style = "font-size:2.3rem"),
    class = paste("vb", cls)
  )
}

pc <- function(title, id, h = "350px") {
  card(full_screen = TRUE, card_header(title), plotlyOutput(id, height = h))
}

ui <- page_sidebar(
  title = "Cambodia Climate MLE",
  theme = bs_theme(
    version = 5,
    primary = "#087e8b",
    secondary = "#06d6a0",
    base_font = font_google("Nunito"),
    heading_font = font_google("Fredoka")
  ),
  fillable = FALSE,
  sidebar = sidebar(
    width = 330,
    div(
      class = "sb-header",
      span("🎛️ Cambodia Climate MLE Console"),
      span(class = "live-dot", title = "Reactive engine live")
    ),
    accordion(
      id = "sb_acc",
      open = c("1. Data & Time", "2. Model & Inference"),
      accordion_panel(
        "1. Data & Time",
        icon = span("🌦️"),
        selectInput(
          "var", "Climate variable",
          c("Air temperature (°C)" = "Tair_C",
            "Wind speed (m/s)" = "Wind_ms",
            "Specific humidity (g/kg)" = "Qair_gkg"),
          "Wind_ms"
        ),
        radioButtons(
          "subset_mode", "Filter mode",
          c("Northeast monsoon (Nov–Mar)" = "nem",
            "Southwest monsoon (May–Sep)" = "swm",
            "Inter-monsoon (Apr, Oct)"    = "inter",
            "Specific month (Jan–Dec)"    = "month",
            "All days, 1961–2014"         = "all",
            "Annual maxima"               = "ann_max"),
          selected = "all"
        ),
        sliderInput(
          "year_range", "Year window",
          min = 1961, max = 2014, value = c(1961, 2014), sep = ""
        ),
        div(
          class = "sb-month-box",
          div(class = "sb-month-title", "📅 Monthly Explorer (Pick Month + Year)"),
          conditionalPanel(
            condition = "input.subset_mode == 'month'",
            selectInput(
              "selected_month", "Month to analyze",
              setNames(1:12, month.name),
              selected = 1
            )
          ),
          plotlyOutput("sb_monthly_mini", height = "175px"),
          helpText(style = "font-size:0.78rem; margin-bottom:0;",
                   "Pick 'Specific month' above to run MLE & diagnostics for that month in your selected year window.")
        )
      ),
      accordion_panel(
        "2. Model & Inference",
        icon = span("🧮"),
        selectInput(
          "dist", "Distribution",
          c("Weibull" = "weibull", "Gamma" = "gamma", "Normal" = "norm")
        ),
        sliderInput("conf_level", "Confidence level", 0.80, 0.99, 0.95, 0.01),
        helpText("Tip: Switching seasons or months helps reduce seasonality, though daily values stay autocorrelated.")
      ),
      accordion_panel(
        "3. Export & Actions",
        icon = span("💾"),
        actionButton("reset_btn", "Reset filters", class = "btn-outline-secondary w-100 mb-2"),
        downloadButton("dl", "Download filtered CSV", class = "btn-primary w-100")
      )
    )
  ),
  tags$head(
    tags$style(HTML(css)),
    tags$script(HTML(js_mood))
  ),
  useBusyIndicators(),
  
  # Hero Banner
  div(
    class = "hero",
    span(class = "sky", "☁️"),
    span(class = "sky2", "🌤️"),
    span(class = "sun", "☀️"),
    span(class = "wave", "🌊"),
    h1("Cambodia Climate MLE 🇰🇭"),
    p(textOutput("story", inline = TRUE)),
    div(class = "mood-pill", textOutput("mood_badge", inline = TRUE))
  ),
  
  # Static Live Climate Pulse Bar
  div(
    class = "pulse-ticker",
    textOutput("pulse_text", inline = TRUE)
  ),
  
  # KPI Row
  layout_column_wrap(
    width = "210px",
    box("Observations", "vb_n", "📅", "v1"),
    box("Average", "vb_mean", "🌏", "v2"),
    box("Highest", "vb_max", "🔥", "v3"),
    box("Largest CDF gap", "vb_fit", "🎯", "v4")
  ),
  
  # Main Tabs
  navset_card_underline(
    nav_panel(
      "🌍 Explore",
      pc("Climate stripes: one bar per year (yearly average)", "stripes", "190px"),
      pc("Year × Month heatmap: spot monsoon shifts at a glance", "heatmap", "360px"),
      pc("Climate clock: press Play to travel through the years", "clock", "460px"),
      pc("Time series (drag the slider to zoom)", "ts_plot"),
      layout_columns(
        col_widths = c(6, 6),
        pc("Histogram", "eda_hist"),
        pc("Monthly spread", "season_plot")
      ),
      card(
        full_screen = TRUE,
        card_header("🏆 Top 10 Most Extreme Recorded Days in Cambodia (Active Filter)"),
        tableOutput("top_extremes")
      )
    ),
    nav_panel(
      "🧮 Estimate",
      div(class = "insight-banner", textOutput("ci_insight", inline = TRUE)),
      card(
        card_header("MLE estimates and score check"),
        tableOutput("mle_table"),
        verbatimTextOutput("ll_summary")
      ),
      card(
        card_header("🎲 What-If Tail-Risk & Return-Period Simulator"),
        uiOutput("threshold_ui"),
        verbatimTextOutput("risk_output")
      ),
      card(
        card_header("Observed Fisher information I(θ)"),
        verbatimTextOutput("fisher_out"),
        helpText("Negative Hessian at the MLE. Its inverse is the asymptotic covariance matrix.")
      ),
      layout_columns(
        col_widths = c(6, 6),
        pc("Score function: parameter 1", "score1"),
        pc("Score function: parameter 2", "score2")
      ),
      card(
        card_header("Wald vs. profile likelihood intervals"),
        tableOutput("ci_table")
      ),
      layout_columns(
        col_widths = c(6, 6),
        pc("Profile: parameter 1", "prof1"),
        pc("Profile: parameter 2", "prof2")
      )
    ),
    nav_panel(
      "⛰️ Likelihood",
      pc("3D surface (drag to rotate)", "surface_3d", "500px"),
      pc("Contour map (✕ marks the MLE)", "contour_plot", "450px")
    ),
    nav_panel(
      "🎮 MLE Game",
      div(class = "insight-banner",
          "Try fitting the distribution by eye! Drag the sliders to match the histogram and maximize your log-likelihood, then hit Reveal True MLE to see how close you got to optim()."),
      layout_columns(
        col_widths = c(4, 8),
        card(
          card_header("Your Manual Guess"),
          uiOutput("game_sliders"),
          actionButton("game_reveal", "✨ Reveal True MLE", class = "btn-primary w-100 mt-2"),
          verbatimTextOutput("game_score")
        ),
        pc("Live Fit Comparison: Histogram vs. Your Guess", "game_plot", "400px")
      )
    ),
    nav_panel(
      "🌪️ Extremes (GEV)",
      helpText("Generalized Extreme Value model fitted to Cambodia's yearly maxima across the selected year window."),
      card(
        card_header("GEV estimates with Wald and profile intervals"),
        tableOutput("gev_table")
      ),
      card(
        card_header("Observed Fisher information"),
        verbatimTextOutput("gev_fisher")
      ),
      pc("Return levels: how big is a 1-in-T-year maximum?", "gev_return"),
      layout_columns(
        col_widths = c(6, 6),
        pc("Profile for shape ξ", "gev_prof"),
        pc("GEV Q-Q plot", "gev_qq")
      )
    ),
    nav_panel(
      "⏳ Dependence",
      div(class = "insight-banner", textOutput("acf_insight", inline = TRUE)),
      pc("Autocorrelation: daily values vs. seasonal anomalies", "acf_daily", "400px"),
      pc("Autocorrelation: annual maxima", "acf_max")
    ),
    nav_panel(
      "🔍 Diagnose",
      pc("Model race: AIC above the best model (shorter is better)", "race", "220px"),
      layout_columns(
        col_widths = c(6, 6),
        pc("Fitted density", "fit_hist"),
        pc("Q-Q plot", "qq_plot")
      ),
      layout_columns(
        col_widths = c(6, 6),
        pc("CDF comparison", "cdf_plot"),
        pc("Quantile residuals", "resid_plot")
      )
    )
  )
)
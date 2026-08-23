# ============================================================================
# VIDEO GAME INDUSTRY ANALYSIS - SHINY DASHBOARD
# Team 13 - MTH208 Project
# Interactive dashboard for exploring gaming data and answering 5 key questions
# ============================================================================

library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)
library(scales)
library(tidyr)

# ============================================================================
# LOAD DATA
# ============================================================================



`%||%` <- function(x, y) if (is.null(x) || (length(x) == 1 && is.na(x))) y else x
to_bool <- function(x) {
  if (is.logical(x)) return(x)
  if (is.numeric(x)) return(x != 0)
  if (is.character(x)) return(tolower(trimws(x)) %in% c("true","t","1","yes","y"))
  as.logical(x)
}


# Sample data structure
create_sample_data <- function() {
  set.seed(123)
  data.frame(
    name = paste("Game", 1:100),
    release_year = sample(2000:2024, 100, replace = TRUE),
    rawg_rating = runif(100, 2, 5),
    rawg_rating_normalized = runif(100, 40, 100),
    metacritic_score = runif(100, 40, 100),
    playtime_hours = rexp(100, 0.1),
    rawg_ratings_count = sample(100:10000, 100, replace = TRUE),
    primary_genre = sample(c("Action", "RPG", "Strategy", "Adventure", "Shooter"), 100, replace = TRUE),
    platform_strategy = sample(c("Multi-Platform", "Exclusive"), 100, replace = TRUE),
    platform_count = sample(1:5, 100, replace = TRUE),
    is_multiplatform = sample(c(TRUE, FALSE), 100, replace = TRUE),
    playtime_category = sample(c("Short (< 5hrs)", "Medium (5-15hrs)", "Long (15-40hrs)", "Very Long (40+hrs)"), 100, replace = TRUE),
    rating_difference = runif(100, -20, 20),
    rating_agreement = sample(c(TRUE, FALSE), 100, replace = TRUE),
    completion_rate = runif(100, 0, 1),
    drop_rate = runif(100, 0, 0.5),
    stringsAsFactors = FALSE
  )
}

# ============================================================================
# UI DEFINITION
# ============================================================================

ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(
    titleWidth = 450,
    title = tags$div(
      class = "logo-inline",
      tags$span(
        tagList(
          icon("gamepad"),   # 🎮 icon
          "Video Game Industry Analysis"
        ),class="logo-text")
    )
  ),
  # Sidebar
  dashboardSidebar(
    width = 275,
    sidebarMenu(
      id = "tabs",
      menuItem("Overview", tabName = "overview", icon = icon("dashboard")),
      menuItem(
        tagList("Critic vs User",
                span("info", class = "menu-badge badge-blue")   # optional badge
        ),
        tabName = "question1", icon = icon("star-half-alt")
      ),
      menuItem("Genre & Platform", tabName = "question2", icon = icon("gamepad")),
      menuItem("Multi-Platform", tabName = "question3", icon = icon("layer-group")),
      menuItem("Playtime", tabName = "question5", icon = icon("clock")),
      menuItem("Data Explorer", tabName = "explorer", icon = icon("table")),
      menuItem("Game Insights", tabName = "game", icon = icon("search")),
      menuItem("About", tabName = "about", icon = icon("info-circle"))
    ),
    
    hr(),
    
    # Global Filters header
    uiOutput("year_ui"),
    
    selectInput("genre_filter", "Genre:",
                choices = c("All Genres" = "all"), multiple = TRUE),
    
    selectInput("platform_filter", "Platform Strategy:",
                choices = c("All" = "all", "Multi-Platform", "Exclusive"),
                selected = "all"),
    
    selectInput("console_type", "Console Type:",
                choices = c("All"="All","Xbox","PC","Playstation","Nintendo"),
                selected = "All"),
    
    selectInput("data_source", "Data Source:",
                choices = c("RAWG (RDS)" = "rawg", "Randomly Calibrated Data" = "steam"),
                selected = "rawg"),
    
    actionButton("reset_filters", "Reset Filters",
                 icon = icon("redo"),
                 class = "btn-warning sidebar-reset")
  ),
  

  # Body
  dashboardBody(
    tags$head(
      tags$style(HTML("
      .main-header .sidebar-toggle {
    float: left;
  }
        .box-header { font-weight: bold; }
        .info-box { min-height: 90px; }
        .small-box { border-radius: 5px; }

        /* Custom styles for info buttons */
        .info-btn {
          margin-left: 10px;
          padding: 2px 8px;
          font-size: 12px;
          cursor: pointer;
          background: white;
        }
        /* Clean professional box style */
        .box {
          border-radius: 10px !important;      /* slightly rounded, not bubble */
          border: 1px solid rgba(255,255,255,0.15) !important; /* soft white border */
          
          box-shadow: 0 0 15px rgba(0,0,0,0.2) !important; /* soft shadow */
        }
        .box, .info-box, .small-box, .panel, .well, .card {
          transition: all 0.25s ease !important;
        }
        
        /* Hover lift + glow effect */
        .box:hover, .info-box:hover, .small-box:hover, .panel:hover, .well:hover, .card:hover {
          transform: translateY(-4px);
          box-shadow: 0 10px 25px rgba(0,0,0,0.35) !important;
          border-color: rgba(255,255,255,0.25) !important;
        }
        
        .box-header {
          border-top-left-radius: 10px !important;
          border-top-right-radius: 10px !important;
        }
        
        /* Ensure no sharp border line under the header */
        .box-header.with-border {
          border-bottom: 1px solid rgba(255,255,255,0.15) !important;
        }
        
        .box { border-radius: 10px !important; overflow: visible !important; }
        .box-header { border-top-left-radius: 10px !important; border-top-right-radius: 10px !important; }
        .box-body   { border-bottom-left-radius: 10px !important; border-bottom-right-radius: 10px !important; }
        
       
          
          /* make the selectize dropdown float above neighboring boxes */
          .selectize-dropdown, .selectize-dropdown-content {
            z-index: 99999 !important;
          }
        
        /* Prevent box from clipping dropdown */
        .box {
          overflow: visible !important;
        }
              .navbar-static-top {
        z-index: 1040 !important;
      }

        /* Modal content styling */
        .modal-body h4 {
          color: #3c8dbc;
          margin-top: 15px;
        }

        .modal-body .formula {
          background-color: #f4f4f4;
          padding: 15px;
          border-left: 4px solid #3c8dbc;
          margin: 10px 0;
          font-family: 'Courier New', monospace;
          font-size: 14px;
        }

        .modal-body .interpretation {
          background-color: #d9edf7;
          padding: 10px;
          border-radius: 4px;
          margin-top: 10px;
        }
        
        
        
            /* ===== About Page Polish ===== */
    .about-hero {
      background: linear-gradient(135deg, rgba(18,50,82,.9), rgba(31,96,150,.75));
      border-radius: 14px;
      padding: 28px;
      margin-bottom: 18px;
      box-shadow: 0 8px 28px rgba(0,0,0,.35);
    }
    
    .about-hero h2 { margin: 0 0 6px 0; font-weight: 800; letter-spacing: .2px; color:white;}
    .about-hero p  { opacity: .9; margin: 0; color:white; }
    
    .kpi {
      background: rgba(255,255,255,.06);
      border: 1px solid rgba(255,255,255,.15);
      border-radius: 12px;
      padding: 16px;
      display: flex; align-items: center; gap: 14px;
      transition: all .25s ease;
    }
    .kpi:hover { transform: translateY(-3px); box-shadow: 0 10px 26px rgba(0,0,0,.35); }
    .kpi i { font-size: 22px; width: 40px; height: 40px; border-radius: 10px;
      display:flex;align-items:center;justify-content:center; background: rgba(127,177,227,.25); }
    
    .about-card {
      background: rgba(255,255,255,.05);
      border: 1px solid rgba(255,255,255,.12);
      border-radius: 12px;
      padding: 18px;
      margin-bottom: 16px;
      transition: all .25s ease;
    }
    .about-card:hover { transform: translateY(-2px); box-shadow: 0 8px 22px rgba(0,0,0,.3); }
    
    .section-title {
      font-weight: 800; margin: 0 0 12px 0; letter-spacing: .3px;
      display:flex; align-items:center; gap:10px;
    }
    .section-title i { opacity:.9; }
    
    .chips { display:flex; flex-wrap:wrap; gap:8px; }
    .chip {
      padding: 6px 10px; border-radius: 999px;
      background: rgba(127,177,227,.18); border: 1px solid rgba(127,177,227,.35);
      font-size: 12px; letter-spacing:.3px; text-transform: none;
    }
    
    .feature {
      display:flex; gap:12px; padding:10px; border-radius:10px;
      background: rgba(255,255,255,.04); border: 1px solid rgba(255,255,255,.08);
    }
    .feature i { font-size:18px; opacity:.9; }
    
    .team-grid { display:grid; grid-template-columns: repeat(auto-fit, minmax(220px, 1fr)); gap:14px; }
    .team-card {
      background: rgba(255,255,255,.06); border:1px solid rgba(255,255,255,.12);
      border-radius:12px; padding:16px; text-align:center; transition:.25s;
    }
    .team-card:hover { transform: translateY(-3px); box-shadow: 0 10px 22px rgba(0,0,0,.35); }
    .team-avatar {
      width:56px; height:56px; border-radius:50%; margin:6px auto 10px;
      background: linear-gradient(145deg, #3e7bb6, #1f5a8b);
      display:flex;align-items:center;justify-content:center; font-size:22px;
    }
    
    .note {
      background: rgba(255,255,255,.06);
      border-left: 4px solid #7fb1e3;
      border-radius:10px; padding:12px 14px; margin-top:8px;
      font-size: 13px;
    }
    
    
    
    
    /* --- Overview polish (minimal changes) --- */
    
    /* ValueBoxes: subtle glass + clean text */
     .small-box {
       border-radius: 10px !important;
       border: 1px solid rgba(255,255,255,0.14) !important;
       box-shadow: 0 6px 18px rgba(0,0,0,0.25) !important;
     }
    .small-box .icon { opacity: .9; }
    .small-box .inner h3, .small-box .inner p { color: #fff !important; }
    
    /* Box titles: align icon button nicely */
    .box .box-title { display: inline-flex; align-items: center; gap: 8px; }
    .info-btn { background: transparent; border: none; color: #7fb1e3 !important; padding: 0 6px; }
    .info-btn:hover { color: #ffffff !important; transform: scale(1.12); cursor: pointer; }
    
    /* Slightly tighter plot paddings */
    .box .box-body { padding-top: 14px !important; }
    
    /* Keep dropdowns/legends visible (just in case) */
    .box, .box-body { overflow: visible !important; }
    .selectize-dropdown { z-index: 99999 !important; }
    
    
    
    
    /* === GLOBAL THEME IMPROVEMENTS === */
    
    .box:hover {
      transform: translateY(-4px);
      box-shadow: 0px 14px 32px rgba(0,0,0,0.45) !important;
    }
    
    .box-title {
      font-weight: 600;
      color: #ffffff !important;
    }
    
    /* Plot background */
    .plotly, .js-plotly-plot, .plot-container {
      background: rgba(255,255,255,0.02) !important;
      border-radius: 10px;
    }
    
    /* Value Boxes */
    .small-box {
      border-radius: 12px !important;
      border: 1px solid rgba(255,255,255,0.12) !important;
      box-shadow: 0 8px 20px rgba(0,0,0,0.25);
    }
    .small-box .inner h3,
    .small-box .inner p {
      color: #ffffff !important;
    }
    
    
    /* Buttons */
    .btn {
      border-radius: 8px !important;
      transition: all .2s ease;
    }
    .btn:hover {
      transform: translateY(-2px);
      box-shadow: 0px 6px 14px rgba(0,0,0,0.4);
    }
    
    /* Info icons */
    .info-btn {
      background: transparent !important;
      border: none !important;
      color: #89b7ff !important;
    }
    .info-btn:hover {
      color: #d7e8ff !important;
      transform: scale(1.15);
    }
    
    /* ===== Sidebar — sleek, modern, white text ===== */
    .skin-blue .main-sidebar {
      background: #0b111a !important; /* deep dark */
      border-right: 1px solid rgba(255,255,255,0.06);
    }
    .sidebar { color: #ffffff !important; }
    
    /* Brand strip at the top */
    .sidebar-brand {
      display:flex; align-items:center; gap:10px;
      padding: 14px 16px 8px 16px;
      color:#ffffff; 
      border-bottom: 1px solid rgba(255,255,255,0.06);
    }
    .sidebar-brand .fa { font-size:18px; opacity:.9; }
    .brand-title { font-weight: 700; letter-spacing:.3px; }
    
    /* Section title (Global Filters) */
    .sidebar-section-title {
      padding-left: 16px;
      margin-top: 8px;
      margin-bottom: 6px;
      color: #ffffff !important;
      font-weight: 700;
      font-size: 14px;
      letter-spacing: .3px;
    }
    
    /* Sidebar search */
    .sidebar-search { padding: 10px 12px 0 12px; }
    .sidebar-search input.form-control {
      height: 32px !important;
      font-size: 13px !important;
      border-radius: 8px !important;
      background: rgba(255,255,255,0.06) !important;
      border: 1px solid rgba(255,255,255,0.14) !important;
      color: #fff !important;
    }
    
    /* Menu items: pill hover + active accent */
    .skin-blue .sidebar-menu>li>a {
      color: #c9d7e6 !important;
      padding: 10px 10px;
      margin: 6px 10px;                      /* creates pill space */
      border-radius: 10px;
      border-left: 3px solid transparent;
      transition: all .2s ease;
    }
    .skin-blue .sidebar-menu>li>a .fa {
      width: 18px; text-align:center; opacity: .95;
    }
    
    /* Hover state */
    .skin-blue .sidebar-menu>li>a:hover {
      background: rgba(255,255,255,0.06);
      color: #fff !important;
      border-left-color: #57a0ff;            /* accent bar */
      transform: translateX(2px);
    }
    
    /* Active state */
    .skin-blue .sidebar-menu>li.active>a {
      background: linear-gradient(135deg, rgba(31,96,150,.35), rgba(18,50,82,.45));
      color: #fff !important;
      border-left-color: #57a0ff;
      box-shadow: 0 4px 14px rgba(0,0,0,.25) inset;
    }
    
    /* Submenu styles (if you ever add menuSubItem) */
    .skin-blue .sidebar-menu>li>.treeview-menu {
      background: transparent !important;
      padding-left: 4px;
    }
    .skin-blue .treeview-menu>li>a {
      color: #b7c6d8 !important;
      margin: 3px 18px;
      border-radius: 8px;
    }
    .skin-blue .treeview-menu>li>a:hover {
      background: rgba(255,255,255,0.06);
      color: #fff !important;
    }
    
    /* Small badges for menu labels (optional) */
    .menu-badge {
      margin-left: 8px;
      padding: 2px 8px;
      font-size: 10px;
      border-radius: 999px;
      border: 1px solid rgba(255,255,255,0.25);
      background: rgba(255,255,255,0.08);
    }
    .badge-blue {
      border-color: rgba(87,160,255,.55);
      background: rgba(87,160,255,.18);
      color: #d9e9ff;
    }
    
    /* Inputs spacing & reset button in sidebar */
    #sidebarItemExpanded .form-group, .sidebar .form-group {
      padding: 0 12px;
      margin-bottom: 10px;
    }
    .sidebar-reset {
      margin: 8px 12px 14px 12px;
      width: calc(100% - 24px);
      border-radius: 8px !important;
    }
    
    /* Scrollbar (nice & subtle) */
    .main-sidebar::-webkit-scrollbar { width: 8px; }
    .main-sidebar::-webkit-scrollbar-thumb {
      background: rgba(255,255,255,0.14);
      border-radius: 8px;
    }
    
    /* Ensure text is white across sidebar */
    .skin-blue .sidebar a, .skin-blue .sidebar-menu>li.header, .sidebar {
      color: #fff !important;
    }
    
    
    /* ---- Plotly hardening ---- */
    .box { transform: none !important; }                 /* no lifts on containers */
    .box, .info-box, .small-box, .panel, .well, .card {
      transition: box-shadow .25s ease !important;       /* not 'all' */
    }
    .box .js-plotly-plot, .box .plot-container, .box .svg-container {
      position: relative !important;
      z-index: 2 !important;
      min-height: 280px !important;
      opacity: 1 !important;
    }
    
    /* --- Sleek Glass Header Bar --- */
    .skin-blue .main-header .navbar {
      background: rgba(10,12,15,0.82) !important;
      backdrop-filter: blur(10px);
      -webkit-backdrop-filter: blur(10px);
      border-bottom: 1px solid rgba(255,255,255,0.14);
      box-shadow: 0 2px 12px rgba(0,0,0,0.45);
    }
    
    /* Logo / Title strip */
    .skin-blue .main-header .logo {
      background: rgba(10,12,15,0.9) !important;
      backdrop-filter: blur(12px);
      border-right: 1px solid rgba(255,255,255,0.08);
      color: #f4f7fb !important;
      font-weight:600;
      font-size:17px;
      letter-spacing:0.4px;
    }
    
    /* Title style */
    .app-title {
      font-family: 'Poppins', sans-serif;
      font-size:18px;
      font-weight:600;
      color:#e9eef5;
    }
    
    /* Subtle neon underline accent */
    .app-title::after {
      content:'';
      display:block;
      width:180px;
      height:2px;
      margin-top:3px;
      background: linear-gradient(90deg,#4da3ff,#9ac7ff);
      opacity:.8;
      border-radius:10px;
    }
    
    /* Remove twitch hover effect on sidebar items */
    .skin-blue .sidebar-menu > li:hover > a {
      transform:none !important;
    }
    .skin-blue .sidebar-menu > li > a {
      transition:background .2s, padding .2s;
      padding-left:14px !important;
    } 
    
    
    
    /* Sleek navbar background (transparent glass) */
    .skin-blue .main-header .navbar {
      background: rgba(10,12,15,0.82) !important;
      backdrop-filter: blur(10px);
      -webkit-backdrop-filter: blur(10px);
      border-bottom: 1px solid rgba(255,255,255,0.12);
      box-shadow: 0 2px 12px rgba(0,0,0,0.45);
    }
    
    /* Logo strip */
    .skin-blue .main-header .logo {
      background: rgba(10,12,15,0.9) !important;
      color: #eaf1f9 !important;
      font-weight: 600;
    }
    
    /* Gradient title pill with icon attached */
    .brand-wrap{
      display: inline-flex;
      align-items: center;
      gap: 10px;
      padding: 6px 14px 6px 8px;
      margin-left: 4px;
      border-radius: 999px;
      /* Linear gradient */
      background: linear-gradient(90deg, #0f2a44 0%, #2e6ea0 50%, #5aa0e6 100%);
      color: #ffffff;
      box-shadow: 0 6px 16px rgba(0,0,0,0.35);
      transition: all .25s ease;
    }
    
    /* Title text */
    .brand-title{
      font-family: \"Poppins\", \"Segoe UI\", Roboto, Arial, sans-serif;
      font-weight: 600;
      letter-spacing: .4px;
      font-size: 17px;
      white-space: nowrap;
    }
    
    /* The hamburger, attached to the left of the title */
    .custom-toggle{
      display: inline-flex;
      width: 30px;
      height: 30px;
      border-radius: 999px;
      align-items: center;
      justify-content: center;
      text-decoration: none;
      color: #eaf1f9;
      background: rgba(255,255,255,0.18);
      border: 1px solid rgba(255,255,255,0.22);
      transition: all .2s ease;
    }
    .custom-toggle i{ font-size: 14px; }
    
    /* Hover: invert colors (pill + icon) */
    .brand-wrap:hover{
      filter: invert(1) hue-rotate(180deg);
      box-shadow: 0 10px 24px rgba(0,0,0,0.55);
    }
    
    /* Extra: icon-only hover if user hits exactly the button */
    .custom-toggle:hover{
      background: #ffffff;
      color: #0f2a44;
      transform: translateY(-1px);
    }
    
    
    /* --- Reset logo/title to the far left --- */
    .main-header .logo{
      margin-left: 0 !important;
      padding: 0 7px !important;      /* normal padding */
      background: transparent !important;
      border-radius: 0 !important;
      box-shadow: none !important;
      text-align: left !important;
    }
    
    /* Navbar should start right after the title area (match titleWidth above) */
    .main-header .navbar{
      margin-left: 270px !important;
    }
    
    /* Use the DEFAULT AdminLTE hamburger and pin it beside the title */
    .skin-blue .main-header .navbar .sidebar-toggle{
      display: block !important;       /* unhide if anything hid it */
      float: left !important;          /* keep it at the left edge of navbar */
      margin-left: 0 !important;
      margin-right: 8px !important;    /* tiny gap from navbar items */
      background: transparent !important;
    }
    /* Make the logo area a flex row and style the inline toggle */
    .main-header .logo { 
      display: flex; align-items: center; gap: 8px;
      padding: 0 10px !important;
    }
    .logo-inline .attach-toggle {
      display: inline-flex; align-items: center; justify-content: center;
      width: 32px; height: 32px; border-radius: 6px;
      color: #fff; background: rgba(255,255,255,.15);
      border: 1px solid rgba(255,255,255,.25);
      margin-right: 6px;
    }
    .logo-inline .attach-toggle:hover {
      background: #fff; color: #0f2a44;
    }
    
    /* Title text */
    .logo-text { font-weight: 700; font-size: 14px; color: #fff; }
    
     }
    
    /* Ensure navbar starts right after the title block (match titleWidth) */
    .main-header .navbar { margin-left: 270px !important; }
    
    
    
    $(function () {
      // Make the hamburger in the logo actually toggle the sidebar
      $('.main-header .logo .sidebar-toggle').on('click', function (e) {
        e.preventDefault();
        var $navToggle = $('.main-header .navbar .sidebar-toggle');
        if ($navToggle.length) {
          // Use AdminLTE's built-in handler if available
          $navToggle.trigger('click');
        } else {
          // Fallback: manually toggle the class AdminLTE uses
          $('body').toggleClass('sidebar-collapse');
        }
      });
    });
    
    
    /* Make header title match sidebar menu style */
    .logo-text {
      color: #c9d7e6 !important;
      padding: 6px 12px;
      margin-left: 6px;
      border-radius: 10px;
      border-left: 3px solid transparent;
      transition: all .2s ease;
      font-weight: 600;
      font-size: 14px;
      display: inline-block;
    }
    
    /* Hover styling like sidebar tabs */
    .logo-text:hover {
      background: rgba(255,255,255,0.06);
      color: #ffffff !important;
      border-left-color: #57a0ff;
      transform: translateX(2px);
    }
    
    /* Align with icon perfectly */
    .logo-inline {
      display:flex;
      align-items:center;
    }
    /* When sidebar is open and user is on top tab, give active feel */
    .skin-blue .main-header .logo:hover .logo-text {
      background: linear-gradient(135deg, rgba(31,96,150,.35), rgba(18,50,82,.45));
      border-left-color: #57a0ff;
    }
    
    
    /* Make header title EXACTLY like sidebar menu tabs */
    .main-header .logo .logo-text {
      color: #c9d7e6 !important;
      font-size: 14px !important;
      font-weight: 600 !important;
      padding: 10px 14px !important;
      margin-left: 6px !important;
      border-radius: 10px !important;
      border-left: 3px solid transparent !important;
      transition: all .2s ease !important;
      display: inline-block !important;
    }
    
    /* Hover behavior identical to sidebar tabs */
    .main-header .logo .logo-text:hover {
      background: rgba(255,255,255,0.06) !important;
      color: #ffffff !important;
      border-left-color: #57a0ff !important;
      transform: translateX(2px) !important;
    }

    /* Active-like behavior to match the feel */
    .main-header .logo .logo-text.active {
      background: linear-gradient(135deg, rgba(31,96,150,.35), rgba(18,50,82,.45)) !important;
      border-left-color: #57a0ff !important;
      color: #fff !important;
    }")
                )
      ),
    
    

    tabItems(
      # ====================================================================
      # TAB 1: OVERVIEW
      # ====================================================================
      tabItem(
        tabName = "overview",
        h2("Dataset Overview", style = "font-weight: bold;"),

        fluidRow(
          valueBoxOutput("total_games", width = 3),
          valueBoxOutput("avg_rating", width = 3),
          valueBoxOutput("avg_metacritic", width = 3),
          valueBoxOutput("date_range", width = 3)
        ),

        fluidRow(
          box(
            title = "Rating Distribution",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("overview_rating_dist", height = 300)
          ),

          box(
            title = "Games Released Over Time",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("overview_temporal", height = 300)
          )
        ),

        fluidRow(
          box(
            title = "Top 10 Highest Rated Games",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            DTOutput("top_games_table")
          )
        ),

        fluidRow(
          box(
            title = "Genre Distribution",
            status = "warning",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("genre_distribution", height = 300)
          ),

          box(
            title = "Platform Strategy Split",
            status = "warning",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("platform_pie", height = 300)
          )
        )
      ),

      # ====================================================================
      # TAB 2: QUESTION 1 - CRITIC VS USER
      # ====================================================================
      tabItem(
        tabName = "question1",
        h2("Do Critics and Users Agree?", style = "font-weight: bold;"),
        p("Analyzing the correlation between Metacritic scores (critics) and RAWG ratings (users)"),

        fluidRow(
          # Pearson Correlation with Info Button
          column(4,
                 div(style = "position: relative;",
                     infoBoxOutput("correlation_pearson", width = NULL),
                     actionButton("info_pearson",
                                  label = icon("info-circle"),
                                  class = "btn-info info-btn",
                                  style = "position: absolute; top: 10px; right: 10px; z-index: 1000;")
                 )
          ),

          # Spearman Correlation with Info Button
          column(4,
                 div(style = "position: relative;",
                     infoBoxOutput("correlation_spearman", width = NULL),
                     actionButton("info_spearman",
                                  label = icon("info-circle"),
                                  class = "btn-info info-btn",
                                  style = "position: absolute; top: 10px; right: 10px; z-index: 1000;")
                 )
          ),

          # Agreement Rate
          column(4,
                 infoBoxOutput("agreement_rate", width = NULL)
          )
        ),

        fluidRow(
          box(
            title = "Critic vs User Ratings Correlation",
            status = "info",
            solidHeader = TRUE,
            width = 8,
            plotlyOutput("q1_scatter", height = 400)
          ),

          box(
            title = "Rating Difference Distribution",
            status = "info",
            solidHeader = TRUE,
            width = 4,
            plotlyOutput("q1_diff_hist", height = 400)
          )
        ),

        fluidRow(
          box(
            title = "Top Disagreements: Users Rate Higher",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            div(style = "overflow:auto;", DTOutput("user_favorites_table")),
            scrollX=TRUE,
          ),

          box(
            title = "Top Disagreements: Critics Rate Higher",
            status = "warning",
            solidHeader = TRUE,
            width = 6,
            div(style = "overflow:auto;", DTOutput("critic_favorites_table"))
          )
        )
      ),

      # ====================================================================
      # TAB 3: QUESTION 2 - GENRE & PLATFORM
      # ====================================================================
      tabItem(
        tabName = "question2",
        h2("Which Genres and Platforms Perform Best?", style = "font-weight: bold;"),
        p("Comparing performance across genres and platform categories"),

        fluidRow(
          box(
            title = "Controls",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            # elevate this box so its dropdown sits above the next box
            div(style = "position: relative; z-index: 3000;",
                fluidRow(
                  column(4, selectInput("q2_metric", "Performance Metric:", 
                                        choices = c("Average Rating"="avg_rating",
                                                    "Median Rating"="median_rating",
                                                    "Number of Games"="count",
                                                    "Avg Playtime"="avg_playtime"))),
                  column(4, selectInput("q2_view", "View:", 
                                        choices = c("By Genre"="genre","By Platform"="platform"))),
                  column(4, sliderInput("q2_top_n", "Show Top N:", 5, 15, 10, step = 1))
                )
            )
          )
        ),

        fluidRow(
          box(
            title = "Performance Comparison",
            status = "primary",
            solidHeader = TRUE,
            width = 8,
            plotlyOutput("q2_performance_bar", height = 400)
          ),

          box(
            title = "Statistics Summary",
            status = "info",
            solidHeader = TRUE,
            width = 4,
            div(style = "height:400px;overflow:auto;", DTOutput("q2_stats_table"))
          )
        ),

        fluidRow(
          box(
            title = "Rating vs Popularity by Genre",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            plotlyOutput("q2_bubble_plot", height = 400)
          )
        ),

        fluidRow(
          box(
            title = "Temporal Trends",
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            plotlyOutput("q2_temporal_trends", height = 350)
          )
        )
      ),

      # ====================================================================
      # TAB 4: QUESTION 3 - MULTI-PLATFORM VS EXCLUSIVE
      # ====================================================================
      tabItem(
        tabName = "question3",
        h2("Do Multi-Platform v/s Exclusives?", style = "font-weight: bold;"),
        p("Comparing ratings and performance between multi-platform and exclusive releases"),

        fluidRow(
          infoBoxOutput("multi_avg_rating", width = 4),
          infoBoxOutput("exclusive_avg_rating", width = 4),
          # infoBoxOutput("platform_ttest", width = 4)
          column(
            4,
            div(
              style = "position: relative;",
              infoBoxOutput("platform_ttest", width = NULL),
              actionButton(
                "info_ttest",
                label = NULL,
                icon = icon("info-circle"),
                class = "btn-info info-btn",
                style = "position: absolute; top: 10px; right: 10px; z-index: 1000;"
              )
            )
          )

        ),

        fluidRow(
          box(
            title = "Rating Distribution Comparison",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("q3_boxplot", height = 400)
          ),

          box(
            title = "Rating Density",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("q3_density", height = 400)
          )
        ),

        fluidRow(
          box(
            title = "Effect of Platform Count on Rating",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("q3_platform_count", height = 350)
          ),

          box(
            title = "Platform Strategy by Genre",
            status = "warning",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("q3_by_genre", height = 350)
          )
        ),

        fluidRow(
          box(
            title = "Statistical Summary",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            DTOutput("q3_stats_table")
          )
        )
      ),

      # ====================================================================
      # TAB 5: QUESTION 5 - PLAYTIME VS SATISFACTION
      # ====================================================================
      tabItem(
        tabName = "question5",
        h2("Playtime Correlation with Satisfaction", style = "font-weight: bold;"),
        p("Exploring the relationship between average playtime and game ratings"),

        fluidRow(
          infoBoxOutput("playtime_correlation", width = 4),
          infoBoxOutput("avg_playtime", width = 4),
          infoBoxOutput("playtime_games_count", width = 4)
        ),

        fluidRow(
          box(
            title = "Playtime vs Rating Correlation",
            status = "primary",
            solidHeader = TRUE,
            width = 8,
            plotlyOutput("q5_scatter", height = 400)
          ),

          box(
            title = "Rating by Playtime Category",
            status = "info",
            solidHeader = TRUE,
            width = 4,
            plotlyOutput("q5_boxplot", height = 400)
          )
        ),

        fluidRow(
          box(
            title = "Playtime Distribution",
            status = "success",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("q5_histogram", height = 350)
          ),

          box(
            title = "Completion Rate vs Rating",
            status = "warning",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("q5_completion", height = 350)
          )
        ),

        fluidRow(
          box(
            title = "Playtime Statistics by Category",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            DTOutput("q5_category_table")
          )
        )
      ),

      # ====================================================================
      # TAB 6: DATA EXPLORER
      # ====================================================================
      tabItem(
        tabName = "explorer",
        h2("Data Explorer", style = "font-weight: bold;"),
        p("Explore the complete dataset with search and filtering capabilities"),

        fluidRow(
          box(
            title = "Column Selection",
            status = "primary",
            solidHeader = TRUE,
            width = 12,

            fluidRow(
              column(6,
                     selectInput("explorer_columns",
                                 "Select Columns to Display:",
                                 choices = NULL,
                                 multiple = TRUE)
              ),
              column(3,
                     downloadButton("download_filtered", "Download Filtered Data",
                                    class = "btn-success",
                                    style = "margin-top: 25px;")
              ),
              column(3,
                     downloadButton("download_all", "Download All Data",
                                    class = "btn-info",
                                    style = "margin-top: 25px;")
              )
            )
          )
        ),

        fluidRow(
          box(
            title = "Dataset",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            DTOutput("explorer_table")
          )
        )
      ),
      
      
      # ====================================================================
      # TAB 8: GAME INSIGHTS (SEARCH)
      # ====================================================================
      tabItem(
        tabName = "game",
        h2("Game Insights", style = "font-weight: bold;"),
        p("Search a game by name to see its quick stats, critic vs user comparison, and similar games."),
        
        # Search controls
        fluidRow(
          box(
            title = "Find a Game",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            fluidRow(
              column(
                8,
                selectizeInput(
                  "game_query",
                  "Search game title:",
                  choices = NULL, multiple = FALSE,
                  options = list(
                    placeholder = "Type and select a game…",
                    create = TRUE,            # let users type a new name if not listed
                    maxOptions = 5000
                  )
                )
              ),
              column(
                2,
                actionButton("game_go", "Search", icon = icon("search"),
                             class = "btn btn-info", style = "margin-top:25px; width:100%;")
              ),
              column(
                2,
                actionButton("game_clear", "Clear", icon = icon("times"),
                             class = "btn btn-default", style = "margin-top:25px; width:100%;")
              )
            )
          )
        ),
        
        # KPI row
        fluidRow(
          valueBoxOutput("gi_title", width = 6),
          valueBoxOutput("gi_year",  width = 2),
          valueBoxOutput("gi_rating", width = 2),
          valueBoxOutput("gi_meta",   width = 2)
        ),
        
        # Comparison + facts
        fluidRow(
          box(
            title = "Critic vs User",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("gi_compare_bar", height = 320)
          ),
          box(
            title = "Game Facts",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            DTOutput("gi_facts")
          )
        ),
        
        # Similar games
        fluidRow(
          box(
            title = "Similar Games (same genre, highest user rating)",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            DTOutput("gi_similar")
          )
        )
      ),
      

      # ====================================================================
      # TAB 7: ABOUT
      # ====================================================================
      
      tabItem(
        tabName = "about",
        
        # Hero
        div(class = "about-hero",
            h2("About This Dashboard"),
            p("Interactive analytics on the video game industry using RAWG data, with clean visuals and explainable stats.")
        ),
        
        # Quick KPIs row
        fluidRow(
          column(3, div(class="kpi", icon("database"),  div(tagList(
            div(style="opacity:.7;font-size:12px; text-transform:uppercase;", "Sample Size"),
            div(style="font-weight:800;font-size:18px;", "2000+ games")
          )))),
          column(3, div(class="kpi", icon("calendar-alt"), div(tagList(
            div(style="opacity:.7;font-size:12px;text-transform:uppercase;", "Date Range"),
            div(style="font-weight:800;font-size:18px;", "2000–2024")
          )))),
          column(3, div(class="kpi", icon("star"), div(tagList(
            div(style="opacity:.7;font-size:12px;text-transform:uppercase;", "Metrics"),
            div(style="font-weight:800;font-size:18px;", "Ratings • Playtime")
          )))),
          column(3, div(class="kpi", icon("project-diagram"), div(tagList(
            div(style="opacity:.7;font-size:12px;text-transform:uppercase;", "Analyses"),
            div(style="font-weight:800;font-size:18px;", "Correlation • t-test • Trends")
          ))))
        ),
        
        # Overview + Research questions
        fluidRow(
          column(
            6,
            div(class="about-card",
                div(class="section-title", icon("info-circle"), "Project Overview"),
                p("This dashboard explores how games perform across critics and players, genres, platforms, and playtime. 
            It’s designed for quick insight and deeper drilldowns with consistent filters and helpful info modals.")
            )
          ),
          column(
            6,
            div(class="about-card",
                div(class="section-title", icon("question-circle"), "Research Questions"),
                div(class="chips",
                    span(class="chip", "Critics vs Users: agreement?"),
                    span(class="chip", "Top Genres & Platforms"),
                    span(class="chip", "Multi-platform vs Exclusives"),
                    span(class="chip", "Price vs Rating (future)"),
                    span(class="chip", "Playtime vs Satisfaction")
                ),
                div(class="note",
                    HTML("<strong>Tip:</strong> Click the <i class='fa fa-info-circle'></i> icons on charts to learn what each metric means.")
                )
            )
          )
        ),
        
        # Methodology + Features
        fluidRow(
          column(
            6,
            div(class="about-card",
                div(class="section-title", icon("flask"), "Methodology"),
                div(class="feature", icon("download"),
                    div(tagList(strong("Data Source"), p("RAWG API-derived dataset; normalized to consistent fields.")))),
                br(),
                div(class="feature", icon("sliders-h"),
                    div(tagList(strong("Global Filters"), p("Year, genre, platform strategy, and console type.")))),
                br(),
                div(class="feature", icon("microscope"),
                    div(tagList(strong("Analysis"),
                                HTML("Pearson/Spearman correlation, Welch’s t-test, grouped stats, temporal trends."))))
            )
          ),
          column(
            6,
            div(class="about-card",
                div(class="section-title", icon("star-half-alt"), "Key Features"),
                div(class="feature", icon("chart-line"),
                    div(tagList(strong("Interactive Visuals"), p("Plotly charts with tooltips and smooth hover.")))),
                br(),
                div(class="feature", icon("filter"),
                    div(tagList(strong("Unified Filters"), p("All charts respond to your selections instantly.")))),
                br(),
                div(class="feature", icon("file-export"),
                    div(tagList(strong("Data Export"), p("Download filtered datasets for reports or modeling."))))
            )
          )
        ),
        
        # Team
        div(class="about-card",
            div(class="section-title", icon("users"), "Team 13 – MTH208 Project"),
            div(class="team-grid",
                div(class="team-card",
                    div(class="team-avatar", icon("user")),
                    h4("Karthik Rao Varam"), p("")
                ),
                div(class="team-card",
                    div(class="team-avatar", icon("user")),
                    h4("Sanskaar Srivastava"), p("")
                ),
                div(class="team-card",
                    div(class="team-avatar", icon("user")),
                    h4("Hardik Singhal"), p("")
                )
            )
        ),
        
        # Limitations & Future work
        fluidRow(
          column(
            6,
            div(class="about-card",
                div(class="section-title", icon("exclamation-triangle"), "Limitations"),
                tags$ul(
                  tags$li("Bias towards popular titles."),
                  tags$li("Incomplete metadata for older/indie games."),
                  tags$li("Not all games have Metacritic scores."),
                  tags$li("Correlational results—no causal claims.")
                )
            )
          ),
          column(
            6,
            div(class="about-card",
                div(class="section-title", icon("rocket"), "Future Enhancements"),
                tags$ul(
                  tags$li("Steam price data & price–rating analysis."),
                  tags$li("Forecasting genre/platform trends."),
                  tags$li("ML rating prediction models."),
                  tags$li("Sentiment analysis of user reviews.")
                )
            )
          )
        )
      )
    )
  )
)

# ============================================================================
# SERVER LOGIC
# ============================================================================

server <- function(input, output, session) {

  # Load or create data (choose RAWG RDS or Steam CSV based on dropdown)
  game_data <- reactive({
    src <- input$data_source %||% "rawg"
    tryCatch({
      if (identical(src, "rawg")) {
        # RAWG (default)—your RDS
        if (file.exists("data/game_data_for_analysis_20251103.rds")) {
          readRDS("data/game_data_for_analysis_20251103.rds")
        } else if (file.exists("data/game_data_for_analysis.rds")) {
          readRDS("data/game_data_for_analysis.rds")
        } else if (file.exists("data/game_data_for_analysis_20251103.csv")) {
          read.csv("data/game_data_for_analysis_20251103.csv", stringsAsFactors = FALSE)
        } else {
          create_sample_data()
        }
      } else {
        # Steam CSV
        steam_path <- "data/steam_2000_games.csv"   # <--- change if your filename differs
        validate(need(file.exists(steam_path),
                      paste0("Steam CSV not found at '", steam_path, "'. Place it there or update the path.")))
        raw <- read.csv(steam_path, stringsAsFactors = FALSE)
        transform_steam_dataset(raw)
      }
    }, error = function(e) {
      warning("Fell back to sample data: ", conditionMessage(e))
      create_sample_data()
    })
  })
  get_game_match <- function(df, query) {
  if (is.null(query) || !nzchar(trimws(query))) return(df[0, , drop = FALSE])
  q <- tolower(trimws(query))

  # exact
  m <- df[tolower(df$name) == q, , drop = FALSE]
  if (nrow(m) > 0) return(m[1, , drop = FALSE])

  # substring (pick best-rated)
  m <- df[grepl(q, df$name, ignore.case = TRUE), , drop = FALSE]
  if (nrow(m) > 0) {
    m <- m[order(-m$rawg_rating, -m$rawg_ratings_count %||% 0), , drop = FALSE]
    return(m[1, , drop = FALSE])
  }

  # fuzzy (closest edit distance)
  idx <- which.min(adist(tolower(df$name), q))
  if (length(idx) && is.finite(idx)) return(df[idx, , drop = FALSE])

  df[0, , drop = FALSE]
}

  
  isSteam <- reactive({
    input$data_source == "steam"
  })
  
  output$year_ui <- renderUI({
    df <- game_data()
    rng <- range(df$release_year, na.rm = TRUE)
    sliderInput(
      "year_range", "Release Year:",
      min = rng[1], max = rng[2],
      value = rng, step = 1, ticks = FALSE, sep = ""
    )
  })
  
  # Update genre filter choices
  observe({
    df <- game_data()
    genres <- sort(unique(df$primary_genre[!is.na(df$primary_genre)]))
    updateSelectInput(session, "genre_filter",
                      choices = c("All Genres" = "all", genres),
                      selected = "all")
  })
  
  # Populate search list with unique names
  observe({
    df <- game_data()
    nm <- sort(unique(df$name[!is.na(df$name) & nzchar(df$name)]))
    updateSelectizeInput(session, "game_query", choices = nm, server = TRUE)
  })
  

  # Update explorer column choices
  observe({
    df <- game_data()
    key_cols <- c("name", "release_year", "rawg_rating", "metacritic_score",
                  "primary_genre", "platform_strategy", "playtime_hours",
                  "rawg_ratings_count", "rating_difference")
    available_cols <- intersect(key_cols, names(df))

    updateSelectInput(session, "explorer_columns",
                      choices = names(df),
                      selected = available_cols)
  })
  
  to_bool <- function(x) {
    if (is.logical(x)) return(x)
    if (is.numeric(x)) return(x != 0)
    if (is.character(x)) {
      v <- tolower(trimws(x))
      return(v %in% c("true","t","1","yes","y"))
    }
    rep(FALSE, length(x))
  }
  
  
  # Filtered data based on global filters
  filtered_data <- reactive({
    df <- game_data()

    # Year filter
    df <- df %>%
      dplyr::filter(release_year >= input$year_range[1],
                    release_year <= input$year_range[2],rawg_rating>0)

    # Genre filter
    if (!"all" %in% input$genre_filter && !is.null(input$genre_filter)) {
      df <- df %>% dplyr::filter(primary_genre %in% input$genre_filter)
    }

    # Platform strategy filter
    if (input$platform_filter != "all") {
      df <- df %>% dplyr::filter(platform_strategy == input$platform_filter)
    }

    # Console filter (PC / PlayStation / Xbox / Nintendo)
    if (!is.null(input$console_type) && input$console_type != "All") {
      col_map <- list(
        "PC"          = "has_pc",
        "Playstation" = "has_playstation",   # matches your UI spelling
        "Xbox"        = "has_xbox",
        "Nintendo"    = "has_nintendo"
      )
      col <- col_map[[input$console_type]]
      if (!is.null(col) && col %in% names(df)) {
        v <- to_bool(df[[col]])
        df <- df[which(!is.na(v) & v), , drop = FALSE]
      } # if column missing, silently skip
    }

    df
  })
  

  # Reset filters
  observeEvent(input$reset_filters, {
    df <- game_data()
    updateSliderInput(session, "year_range",
                      value = c(min(df$release_year, na.rm = TRUE),
                                max(df$release_year, na.rm = TRUE)))
    updateSelectInput(session, "genre_filter", selected = "all")
    updateSelectInput(session, "platform_filter", selected = "all")
  })
  
  observeEvent(input$info_ttest, {
    showModal(modalDialog(
      title = tagList(icon("info-circle"), " Two-Sample t-Test (Multi-Platform vs Exclusive)"),
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Close"),
      tags$div(
        h4("What it tests"),
        p("Whether the average rating of multi-platform games differs from the average rating of exclusive games."),
        
        h4("Hypotheses"),
        div(class = "interpretation",
            tags$ul(
              tags$li(HTML("<strong>H<sub>0</sub>:</strong> μ<sub>multi</sub> = μ<sub>excl</sub> (no difference)")),
              tags$li(HTML("<strong>H<sub>A</sub>:</strong> μ<sub>multi</sub> ≠ μ<sub>excl</sub> (there is a difference)"))
            )
        ),
        
        h4("Test statistic (Welch’s t)"),
        withMathJax(
          div(class = "formula",
              "$$ t = \\frac{\\bar{x}_1 - \\bar{x}_2}{\\sqrt{\\frac{s_1^2}{n_1} + \\frac{s_2^2}{n_2}}} $$"
          )
        ),
        
        h4("Interpretation"),
        div(class = "interpretation",
            tags$ul(
              tags$li("Small p-value (e.g., p < 0.05): reject H0 → the mean ratings differ."),
              tags$li("Large p-value: insufficient evidence of a difference."),
              tags$li("Effect size (Cohen’s d) helps judge practical importance.")
            )
        ),
        
        h4("Assumptions (practical)"),
        tags$ul(
          tags$li("Observations are independent within and between groups."),
          tags$li("Ratings are roughly symmetric; Welch’s test is robust to variance differences.")
        ),
        
        h4("In this dashboard"),
        p("We compare RAWG ratings between the two groups and show the p-value inside the info box. 
         A “Significant” label appears when p < 0.05.")
      )
    ))
  })
  

  # ====================================================================
  # OVERVIEW TAB OUTPUTS
  # ====================================================================

  output$total_games <- renderValueBox({
    valueBox(
      nrow(filtered_data()),
      "Total Games",
      icon = icon("gamepad"),
      color = "aqua"
    )
  })

  output$avg_rating <- renderValueBox({
    avg <- mean(filtered_data()$rawg_rating, na.rm = TRUE)
    valueBox(
      sprintf("%.2f / 5.0", avg),
      "Average RAWG Rating",
      icon = icon("star"),
      color = "green"
    )
  })

  output$avg_metacritic <- renderValueBox({
    avg <- mean(filtered_data()$metacritic_score, na.rm = TRUE)
    valueBox(
      sprintf("%.1f / 100", avg),
      "Average Metacritic",
      icon = icon("trophy"),
      color = "yellow"
    )
  })

  output$date_range <- renderValueBox({
    df <- filtered_data()
    range_text <- sprintf("%d - %d",
                          min(df$release_year, na.rm = TRUE),
                          max(df$release_year, na.rm = TRUE))
    valueBox(
      range_text,
      "Year Range",
      icon = icon("calendar"),
      color = "purple"
    )
  })

  output$overview_rating_dist <- renderPlotly({
    df <- filtered_data()

    p <- ggplot(df, aes(x = rawg_rating)) +
      geom_histogram(bins = 30, fill = "#3498db", color = "white", alpha = 0.8) +
      geom_vline(xintercept = mean(df$rawg_rating, na.rm = TRUE),
                 color = "red", linetype = "dashed", linewidth = 1) +
      labs(x = "RAWG Rating", y = "Count") +
      theme_minimal()

    ggplotly(p) %>%
      layout(showlegend = FALSE)
  })

  output$overview_temporal <- renderPlotly({
    df <- filtered_data() %>%
      group_by(release_year) %>%
      summarise(count = n(), .groups = "drop")

    p <- plot_ly(df, x = ~release_year, y = ~count, type = "bar",
                 marker = list(color = "#9b59b6")) %>%
      layout(xaxis = list(title = "Release Year"),
             yaxis = list(title = "Number of Games"))

    p
  })

  output$top_games_table <- renderDT({
    df <- filtered_data() %>%
      arrange(desc(rawg_rating)) %>%
      select(name, release_year, rawg_rating, metacritic_score,
             primary_genre, platform_strategy) %>%
      head(10)

    datatable(df,
              options = list(pageLength = 10, dom = 't'),
              rownames = FALSE) %>%
      formatRound(c("rawg_rating", "metacritic_score"), 2)
  })

  output$genre_distribution <- renderPlotly({
    df <- filtered_data() %>%
      count(primary_genre) %>%
      arrange(desc(n)) %>%
      head(10)

    plot_ly(df, x = ~reorder(primary_genre, n), y = ~n, type = "bar",
            marker = list(color = "#e67e22")) %>%
      layout(xaxis = list(title = ""),
             yaxis = list(title = "Count"),
             margin = list(l = 100))
  })

  output$platform_pie <- renderPlotly({
    df <- filtered_data() %>%
      count(platform_strategy)

    plot_ly(df, labels = ~platform_strategy, values = ~n, type = "pie",
            marker = list(colors = c("#3498db", "#e74c3c"))) %>%
      layout(showlegend = TRUE)
  })

  # ====================================================================
  # QUESTION 1 OUTPUTS
  # ====================================================================

  output$correlation_pearson <- renderInfoBox({
    df <- filtered_data() %>%
      filter(!is.na(rawg_rating_normalized) & !is.na(metacritic_score))

    if (nrow(df) > 2) {
      cor_val <- cor(df$rawg_rating_normalized, df$metacritic_score,
                     use = "complete.obs")

      infoBox(
        "Pearson Correlation",
        sprintf("r = %.3f", cor_val),
        icon = icon("chart-line"),
        color = "blue"
      )
    } else {
      infoBox("Pearson Correlation", "N/A", icon = icon("chart-line"), color = "blue")
    }
  })

  output$correlation_spearman <- renderInfoBox({
    df <- filtered_data() %>%
      filter(!is.na(rawg_rating_normalized) & !is.na(metacritic_score))

    if (nrow(df) > 2) {
      cor_val <- cor(df$rawg_rating_normalized, df$metacritic_score,
                     method = "spearman", use = "complete.obs")

      infoBox(
        "Spearman Correlation",
        sprintf("ρ = %.3f", cor_val),
        icon = icon("chart-area"),
        color = "purple"
      )
    } else {
      infoBox("Spearman Correlation", "N/A", icon = icon("chart-area"), color = "purple")
    }
  })

  output$agreement_rate <- renderInfoBox({
    df <- filtered_data()

    if ("rating_agreement" %in% names(df)) {
      rate <- mean(df$rating_agreement, na.rm = TRUE) * 100

      infoBox(
        "Agreement Rate",
        sprintf("%.1f%%", rate),
        icon = icon("handshake"),
        color = "green"
      )
    } else {
      infoBox("Agreement Rate", "N/A", icon = icon("handshake"), color = "green")
    }
  })

  # Pearson Correlation Info Modal
  observeEvent(input$info_pearson, {
    showModal(modalDialog(
      title = tags$div(
        icon("chart-line"),
        " Pearson Correlation Coefficient"
      ),
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Close"),

      tags$div(
        h4("What is Pearson Correlation?"),
        p("The Pearson correlation coefficient (r) measures the ",
          strong("linear relationship"),
          " between two continuous variables. It indicates both the strength and direction of the relationship."),

        h4("Formula"),
        div(class = "formula",
            HTML("
            <div style='text-align: center;'>
              <img src='https://latex.codecogs.com/svg.latex?r%20%3D%20%5Cfrac%7B%5Csum%28x_i%20-%20%5Cbar%7Bx%7D%29%28y_i%20-%20%5Cbar%7By%7D%29%7D%7B%5Csqrt%7B%5Csum%28x_i%20-%20%5Cbar%7Bx%7D%29%5E2%7D%20%5Csqrt%7B%5Csum%28y_i%20-%20%5Cbar%7By%7D%29%5E2%7D%7D' alt='Pearson formula'>
            </div>
            <br>
            <strong>Where:</strong><br>
            • x<sub>i</sub>, y<sub>i</sub> = individual data points<br>
            • x̄, ȳ = means of x and y<br>
          ")
        ),

        h4("Interpretation"),
        div(class = "interpretation",
            tags$ul(
              tags$li(strong("r = 1:"), " Perfect positive linear relationship"),
              tags$li(strong("r = 0:"), " No linear relationship"),
              tags$li(strong("r = -1:"), " Perfect negative linear relationship"),
              tags$li(strong("|r| > 0.7:"), " Strong correlation"),
              tags$li(strong("0.3 < |r| < 0.7:"), " Moderate correlation"),
              tags$li(strong("|r| < 0.3:"), " Weak correlation")
            )
        ),

        h4("In This Context"),
        p("We're measuring how ", strong("Metacritic scores"), " (professional critics) correlate with ",
          strong("RAWG ratings"), " (user ratings). A high positive correlation means critics and users tend to agree.")
      )
    ))
  })

  # Spearman Correlation Info Modal
  observeEvent(input$info_spearman, {
    showModal(modalDialog(
      title = tags$div(
        icon("chart-area"),
        " Spearman Correlation Coefficient"
      ),
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Close"),

      tags$div(
        h4("What is Spearman Correlation?"),
        p("The Spearman correlation coefficient (ρ) measures the ",
          strong("monotonic relationship"),
          " between two variables using their ",
          strong("ranks"),
          " rather than raw values. It's more robust to outliers and non-linear relationships."),

        h4("Formula"),
        div(class = "formula",
            HTML("
            <div style='text-align: center;'>
              <img src='https://latex.codecogs.com/svg.latex?%5Crho%20%3D%201%20-%20%5Cfrac%7B6%20%5Csum%20d_i%5E2%7D%7Bn%28n%5E2%20-%201%29%7D' alt='Spearman formula'>
            </div>
            <br>
            <strong>Where:</strong><br>
            • d<sub>i</sub> = difference between ranks of corresponding values<br>
            • n = number of observations<br>
            <br>
            <em>Note: This is the simplified formula. When there are tied ranks, Pearson's correlation is computed on the ranks.</em>
          ")
        ),

        h4("Interpretation"),
        div(class = "interpretation",
            tags$ul(
              tags$li(strong("ρ = 1:"), " Perfect monotonic increasing relationship"),
              tags$li(strong("ρ = 0:"), " No monotonic relationship"),
              tags$li(strong("ρ = -1:"), " Perfect monotonic decreasing relationship"),
              tags$li(strong("Monotonic:"), " As one variable increases, the other consistently increases (or decreases)")
            )
        ),

        h4("Pearson vs Spearman"),
        div(style = "background-color: #fcf8e3; padding: 10px; border-radius: 4px; margin-top: 10px;",
            tags$ul(
              tags$li(strong("Use Pearson when:"), " Data is normally distributed and relationship is linear"),
              tags$li(strong("Use Spearman when:"), " Data has outliers, is ordinal, or relationship is non-linear but monotonic"),
              tags$li(strong("In this analysis:"), " Both are shown to provide a complete picture of critic-user agreement")
            )
        ),

        h4("In This Context"),
        p("Spearman correlation tells us if games that ",
          strong("rank higher"),
          " with critics also ",
          strong("rank higher"),
          " with users, regardless of the exact score differences.")
      )
    ))
  })

  output$q1_diff_hist <- renderPlotly({
    df <- filtered_data()

    if ("rating_difference" %in% names(df)) {
      p <- plot_ly(df, x = ~(20*rawg_rating-metacritic_score), type = "histogram",
                   marker = list(color = "#9b59b6")) %>%
        layout(xaxis = list(title = "Rating Difference (User - Critic)"),
               yaxis = list(title = "Count"))
      p
    } else {
      plot_ly() %>% layout(title = "No data available")
    }
  })
  
  output$q1_scatter <- renderPlotly({
    # df <- game_data()
    df<- filtered_data()
    req(is.data.frame(df), nrow(df) > 0)
    
    # columns: metacritic (0–100), user (0–100)
    meta <- suppressWarnings(as.numeric(df$metacritic_score))
    user <- if ("rawg_rating_normalized" %in% names(df)) {
      # suppressWarnings(as.numeric(df$rawg_rating_normalized))
      suppressWarnings(as.numeric(df$rawg_rating) * 20)
    } else if ("rawg_rating" %in% names(df)) {
      suppressWarnings(as.numeric(df$rawg_rating) * 20) # 0–5 -> 0–100
    } else {
      rep(NA_real_, length(meta))
    }
    nm <- if ("name" %in% names(df)) df$name else paste0("Game ", seq_along(meta))
    
    keep <- is.finite(meta) & is.finite(user)
    req(any(keep), cancelOutput = TRUE)
    dd <- data.frame(
      name = nm[keep],
      metacritic = pmin(100, pmax(0, meta[keep])),
      user = pmin(100, pmax(0, user[keep]))
    )
    
    gg <- ggplot(dd, aes(metacritic, user,
                         text = paste0("<b>", name, "</b>",
                                       "<br>Critic: ", round(metacritic,1),
                                       "<br>User: ", round(user,1)))) +
      geom_point(alpha = 0.85) +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
      scale_x_continuous(name = "Metacritic", limits = range(dd$metacritic, na.rm = TRUE)) +
      scale_y_continuous(name = "User Rating", limits = range(dd$user, na.rm = TRUE))+
    
      theme_minimal()
    
    ggplotly(gg, tooltip = "text") %>%
      layout(hovermode = "closest")
  })
  


  output$user_favorites_table <- renderDT({
    df <- filtered_data()
    

    if ("rating_difference" %in% names(df)) {
      df <- df %>%
        arrange(desc(rating_difference)) %>%
        select(name, rawg_rating_normalized, metacritic_score,
               rating_difference, primary_genre) %>%
        head(10)

      datatable(df, options = list(pageLength = 10, dom = 't'), rownames = FALSE) %>%
        formatRound(2:4, 2)
    } else {
      datatable(data.frame(Message = "No data available"))
    }
  })

  output$critic_favorites_table <- renderDT({
    df <- filtered_data()

    if ("rating_difference" %in% names(df)) {
      df <- df %>%
        arrange(rating_difference) %>%
        select(name, rawg_rating_normalized, metacritic_score,
               rating_difference, primary_genre) %>%
        head(10)

      datatable(df, options = list(pageLength = 10, dom = 't'), rownames = FALSE) %>%
        formatRound(2:4, 2)
    } else {
      datatable(data.frame(Message = "No data available"))
    }
  })
  
  ## Search Insights
  
  selected_game <- eventReactive(input$game_go, {
    df <- filtered_data()  # respect global filters
    get_game_match(df, input$game_query)
  }, ignoreInit = TRUE)
  
  observeEvent(input$game_clear, {
    updateSelectizeInput(session, "game_query", selected = character(0))
  })
  
  output$gi_title <- renderValueBox({
    g <- selected_game()
    if (!nrow(g)) return(valueBox("No game selected", "Game", icon = icon("question"), color = "yellow"))
    valueBox(g$name[1], "Game", icon = icon("gamepad"), color = "aqua")
  })
  
  output$gi_year <- renderValueBox({
    g <- selected_game()
    yr <- if (nrow(g)) g$release_year[1] else NA
    valueBox(ifelse(is.finite(yr), yr, "N/A"), "Year", icon = icon("calendar"), color = "purple")
  })
  
  output$gi_rating <- renderValueBox({
    g <- selected_game()
    r <- if (nrow(g)) g$rawg_rating[1] else NA
    valueBox(ifelse(is.finite(r), sprintf("%.2f / 5", r), "N/A"), "User Rating (RAWG)", icon = icon("star"), color = "green")
  })
  
  output$gi_meta <- renderValueBox({
    g <- selected_game()
    m <- if (nrow(g)) g$metacritic_score[1] else NA
    valueBox(ifelse(is.finite(m), sprintf("%.0f / 100", m), "N/A"), "Metacritic", icon = icon("trophy"), color = "blue")
  })
  
  
  output$gi_compare_bar <- renderPlotly({
    g <- selected_game()
    req(nrow(g) == 1)
    
    user100 <- if (is.finite(g$rawg_rating[1])) 20 * as.numeric(g$rawg_rating[1]) else NA
    meta100 <- as.numeric(g$metacritic_score[1])
    
    dd <- data.frame(
      Metric = c("User (RAWG)", "Critic (Metacritic)"),
      Score  = c(user100, meta100)
    )
    
    plot_ly(dd, x = ~Score, y = ~Metric, type = "bar", orientation = "h") %>%
      layout(xaxis = list(title = "Score / 100", range = c(0,100)),
             yaxis = list(title = ""),
             showlegend = FALSE)
  })
  
  output$gi_facts <- renderDT({
    g <- selected_game()
    if (!nrow(g)) return(datatable(data.frame(Message = "No game selected"), options = list(dom = 't')))
    cols <- intersect(c("name","release_year","primary_genre","platform_strategy",
                        "platform_count","rawg_rating","metacritic_score",
                        "rawg_ratings_count","playtime_hours","completion_rate","drop_rate"),
                      names(g))
    df <- as.data.frame(t(g[1, cols, drop = FALSE]))
    df <- data.frame(Field = rownames(df), Value = unname(unlist(df)), row.names = NULL, check.names = FALSE)
    datatable(df, options = list(dom = 't', ordering = FALSE), rownames = FALSE)
  })
  
  output$gi_similar <- renderDT({
    g <- selected_game()
    if (!nrow(g) || is.na(g$primary_genre[1])) {
      return(datatable(data.frame(Message = "Search a game to see similar titles"), options = list(dom = 't')))
    }
    
    df <- filtered_data()
    sim <- df %>%
      dplyr::filter(primary_genre == g$primary_genre[1], name != g$name[1]) %>%
      dplyr::arrange(dplyr::desc(rawg_rating), dplyr::desc(rawg_ratings_count)) %>%
      dplyr::select(name, release_year, rawg_rating, metacritic_score, platform_strategy) %>%
      head(10)
    
    if (!nrow(sim)) sim <- data.frame(Message = "No similar games found under current filters")
    
    datatable(sim, options = list(pageLength = 10, dom = 'tip'), rownames = FALSE) %>%
      {
        if (nrow(sim) && "rawg_rating" %in% names(sim)) formatRound(., "rawg_rating", 2) else .
      } %>%
      {
        if (nrow(sim) && "metacritic_score" %in% names(sim)) formatRound(., "metacritic_score", 0) else .
      }
  })
  
  

  # ====================================================================
  # QUESTION 2 OUTPUTS
  # ====================================================================

  output$q2_performance_bar <- renderPlotly({
    df <- filtered_data()

    if (input$q2_view == "genre") {
      stats <- df %>%
        filter(!is.na(primary_genre)) %>%
        group_by(primary_genre) %>%
        summarise(
          count = n(),
          avg_rating = mean(rawg_rating, na.rm = TRUE),
          median_rating = median(rawg_rating, na.rm = TRUE),
          avg_playtime = mean(playtime_hours, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        arrange(desc(!!sym(input$q2_metric))) %>%
        head(input$q2_top_n)

      x_col <- "primary_genre"
      x_title <- "Genre"
    } else {
      stats <- df %>%
        filter(!is.na(platform_strategy)) %>%
        group_by(platform_strategy) %>%
        summarise(
          count = n(),
          avg_rating = mean(rawg_rating, na.rm = TRUE),
          median_rating = median(rawg_rating, na.rm = TRUE),
          avg_playtime = mean(playtime_hours, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        arrange(desc(!!sym(input$q2_metric)))

      x_col <- "platform_strategy"
      x_title <- "Platform Strategy"
    }

    y_labels <- list(
      "avg_rating" = "Average Rating",
      "median_rating" = "Median Rating",
      "count" = "Number of Games",
      "avg_playtime" = "Average Playtime (hours)"
    )

    plot_ly(stats, x = ~get(x_col), y = ~get(input$q2_metric),
            type = "bar", marker = list(color = "#3498db")) %>%
      layout(xaxis = list(title = x_title),
             yaxis = list(title = y_labels[[input$q2_metric]]),
             margin = list(b = 100))
  })

  output$q2_stats_table <- renderDT({
    df <- filtered_data()

    if (input$q2_view == "genre") {
      stats <- df %>%
        filter(!is.na(primary_genre)) %>%
        group_by(primary_genre) %>%
        summarise(
          Games = n(),
          Avg_Rating = mean(rawg_rating, na.rm = TRUE),
          Avg_Metacritic = mean(metacritic_score, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        arrange(desc(Avg_Rating)) %>%
        head(input$q2_top_n)
    } else {
      stats <- df %>%
        filter(!is.na(platform_strategy)) %>%
        group_by(platform_strategy) %>%
        summarise(
          Games = n(),
          Avg_Rating = mean(rawg_rating, na.rm = TRUE),
          Avg_Metacritic = mean(metacritic_score, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        arrange(desc(Avg_Rating))
    }

    datatable(stats, options = list(pageLength = 10, dom = 't'),
              rownames = FALSE) %>%
      formatRound(2:3, 2)
  })

  output$q2_bubble_plot <- renderPlotly({
    df <- filtered_data() %>%
      filter(!is.na(primary_genre)) %>%
      group_by(primary_genre) %>%
      summarise(
        count = n(),
        avg_rating = mean(rawg_rating, na.rm = TRUE),
        avg_ratings_count = mean(rawg_ratings_count, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      head(15)

    plot_ly(df, x = ~avg_rating, y = ~avg_ratings_count,
            size = ~count, color = ~primary_genre,
            type = "scatter", mode = "markers",
            marker = list(sizemode = "diameter", opacity = 0.7),
            text = ~paste("Genre:", primary_genre, "<br>Count:", count,
                          "<br>Avg Rating:", round(avg_rating, 2))) %>%
      layout(xaxis = list(title = "Average Rating"),
             yaxis = list(title = "Average Ratings Count", type = "log"),
             showlegend = TRUE)
  })

  output$q2_temporal_trends <- renderPlotly({
    df <- filtered_data() %>%
      filter(!is.na(primary_genre))

    top_genres <- df %>%
      count(primary_genre) %>%
      arrange(desc(n)) %>%
      head(5) %>%
      pull(primary_genre)

    temporal <- df %>%
      filter(primary_genre %in% top_genres) %>%
      group_by(release_year, primary_genre) %>%
      summarise(
        count = n(),
        avg_rating = mean(rawg_rating, na.rm = TRUE),
        .groups = "drop"
      )

    plot_ly(temporal, x = ~release_year, y = ~count,
            color = ~primary_genre, type = "scatter", mode = "lines+markers") %>%
      layout(xaxis = list(title = "Release Year"),
             yaxis = list(title = "Number of Games"),
             showlegend = TRUE)
  })

  # ====================================================================
  # QUESTION 3 OUTPUTS
  # ====================================================================

  output$multi_avg_rating <- renderInfoBox({
    df <- filtered_data() %>%
      filter(platform_strategy == "Multi-Platform")

    avg <- mean(df$rawg_rating, na.rm = TRUE)

    infoBox(
      "Multi-Platform Avg",
      sprintf("%.2f", avg),
      icon = icon("layer-group"),
      color = "blue"
    )
  })

  output$exclusive_avg_rating <- renderInfoBox({
    df <- filtered_data() %>%
      filter(platform_strategy == "Exclusive")

    avg <- mean(df$rawg_rating, na.rm = TRUE)

    infoBox(
      "Exclusive Avg",
      sprintf("%.2f", avg),
      icon = icon("lock"),
      color = "red"
    )
  })

  output$platform_ttest <- renderInfoBox({
    df <- filtered_data() %>%
      filter(!is.na(platform_strategy))

    multi <- df %>% filter(platform_strategy == "Multi-Platform") %>% pull(rawg_rating)
    excl <- df %>% filter(platform_strategy == "Exclusive") %>% pull(rawg_rating)

    if (length(multi) > 1 && length(excl) > 1) {
      test <- t.test(multi, excl)
      p_val <- test$p.value

      color_choice <- ifelse(p_val < 0.05, "green", "yellow")
      label <- ifelse(p_val < 0.05, "Significant", "Not Significant")

      infoBox(
        "T-Test Result",
        sprintf("%s (p=%.3f)", label, p_val),
        icon = icon("chart-bar"),
        color = color_choice
      )
    } else {
      infoBox("T-Test Result", "N/A", icon = icon("chart-bar"), color = "yellow")
    }
  })

  output$q3_boxplot <- renderPlotly({
    df <- filtered_data() %>%
      filter(!is.na(platform_strategy))

    plot_ly(df, x = ~platform_strategy, y = ~rawg_rating,
            color = ~platform_strategy, type = "box",
            colors = c("#3498db", "#e74c3c")) %>%
      layout(xaxis = list(title = "Platform Strategy"),
             yaxis = list(title = "RAWG Rating"),
             showlegend = FALSE)
  })

  output$q3_density <- renderPlotly({
    df <- filtered_data() %>%
      filter(!is.na(platform_strategy))

    plot_ly(df, x = ~rawg_rating, color = ~platform_strategy,
            type = "histogram", histnorm = "probability density",
            colors = c("#3498db", "#e74c3c"), opacity = 0.6) %>%
      layout(barmode = "overlay",
             xaxis = list(title = "RAWG Rating"),
             yaxis = list(title = "Density"))
  })

  output$q3_platform_count <- renderPlotly({
    df <- filtered_data() %>%
      filter(platform_count <= 10) %>%
      group_by(platform_count) %>%
      summarise(
        count = n(),
        avg_rating = mean(rawg_rating, na.rm = TRUE),
        se = sd(rawg_rating, na.rm = TRUE) / sqrt(n()),
        .groups = "drop"
      )

    plot_ly(df, x = ~platform_count, y = ~avg_rating,
            type = "scatter", mode = "lines+markers",
            marker = list(size = ~count, color = "#3498db"),
            line = list(color = "#3498db"),
            error_y = list(array = ~se, color = "#95a5a6")) %>%
      layout(xaxis = list(title = "Number of Platforms"),
             yaxis = list(title = "Average Rating"))
  })

  output$q3_by_genre <- renderPlotly({
    df <- filtered_data() %>%
      filter(!is.na(primary_genre) & !is.na(platform_strategy))

    top_genres <- df %>%
      count(primary_genre) %>%
      arrange(desc(n)) %>%
      head(6) %>%
      pull(primary_genre)

    genre_platform <- df %>%
      filter(primary_genre %in% top_genres) %>%
      group_by(primary_genre, platform_strategy) %>%
      summarise(avg_rating = mean(rawg_rating, na.rm = TRUE), .groups = "drop")

    plot_ly(genre_platform, x = ~primary_genre, y = ~avg_rating,
            color = ~platform_strategy, type = "bar",
            colors = c("#3498db", "#e74c3c")) %>%
      layout(barmode = "group",
             xaxis = list(title = "Genre"),
             yaxis = list(title = "Average Rating"),
             margin = list(b = 100))
  })

  output$q3_stats_table <- renderDT({
    df <- filtered_data() %>%
      filter(!is.na(platform_strategy)) %>%
      group_by(platform_strategy) %>%
      summarise(
        Games = n(),
        Avg_Rating = mean(rawg_rating, na.rm = TRUE),
        Median_Rating = median(rawg_rating, na.rm = TRUE),
        SD_Rating = sd(rawg_rating, na.rm = TRUE),
        Avg_Metacritic = mean(metacritic_score, na.rm = TRUE),
        .groups = "drop"
      )

    datatable(df, options = list(dom = 't'), rownames = FALSE) %>%
      formatRound(2:5, 2)
  })

  # ====================================================================
  # QUESTION 5 OUTPUTS
  # ====================================================================

  output$playtime_correlation <- renderInfoBox({
    df <- filtered_data() %>%
      filter(playtime_hours > 0 & !is.na(rawg_rating))

    if (nrow(df) > 2) {
      cor_val <- cor(df$playtime_hours, df$rawg_rating,
                     method = "spearman", use = "complete.obs")

      infoBox(
        "Playtime-Rating Correlation",
        sprintf("ρ = %.3f", cor_val),
        icon = icon("chart-line"),
        color = "purple"
      )
    } else {
      infoBox("Correlation", "N/A", icon = icon("chart-line"), color = "purple")
    }
  })

  output$avg_playtime <- renderInfoBox({
    df <- filtered_data() %>%
      filter(playtime_hours > 0)

    avg <- mean(df$playtime_hours, na.rm = TRUE)

    infoBox(
      "Average Playtime",
      sprintf("%.1f hours", avg),
      icon = icon("clock"),
      color = "green"
    )
  })

  output$playtime_games_count <- renderInfoBox({
    df <- filtered_data() %>%
      filter(playtime_hours > 0)

    infoBox(
      "Games with Playtime",
      nrow(df),
      icon = icon("gamepad"),
      color = "blue"
    )
  })

  output$q5_scatter <- renderPlotly({
    df <- filtered_data() %>%
      filter(playtime_hours > 0 & !is.na(rawg_rating))

    # Add regression line data
    if (nrow(df) > 2) {
      model <- lm(rawg_rating ~ log10(playtime_hours), data = df)
      df$predicted <- predict(model)
    }

    plot_ly(df, x = ~playtime_hours, y = ~rawg_rating,
            type = "scatter", mode = "markers",
            marker = list(size = 8, opacity = 0.6, color = "#3498db",
                          line = list(color = "white", width = 0.5)),
            text = ~paste0("<b>", name, "</b><br>",
                           "Playtime: ", round(playtime_hours, 1), " hrs<br>",
                           "Rating: ", round(rawg_rating, 2)),
            hoverinfo = "text",
            name = "Games") %>%
      add_trace(x = ~playtime_hours, y = ~predicted,
                type = "scatter", mode = "lines",
                line = list(color = "#e74c3c", width = 2),
                name = "Trend Line",
                hoverinfo = "skip") %>%
      layout(
        xaxis = list(
          title = "Average Playtime (hours)",
          type = "log",
          tickmode = "array",
          tickvals = c(1, 2, 5, 10, 20, 50, 100, 200),
          ticktext = c("1", "2", "5", "10", "20", "50", "100", "200"),
          gridcolor = "#e0e0e0"
        ),
        yaxis = list(
          title = "RAWG Rating",
          range = c(1.5, 5.5),
          gridcolor = "#e0e0e0"
        ),
        plot_bgcolor = "#f8f9fa",
        hovermode = "closest"
      )
  })

  output$q5_boxplot <- renderPlotly({
    df <- filtered_data()

    if ("playtime_category" %in% names(df)) {
      df <- df %>% filter(!is.na(playtime_category))

      plot_ly(df, x = ~playtime_category, y = ~rawg_rating,
              type = "box", color = ~playtime_category) %>%
        layout(xaxis = list(title = "Playtime Category"),
               yaxis = list(title = "RAWG Rating"),
               showlegend = FALSE,
               margin = list(b = 100))
    } else {
      plot_ly() %>% layout(title = "No playtime category data")
    }
  })

  output$q5_histogram <- renderPlotly({
    df <- filtered_data() %>%
      filter(playtime_hours > 0)

    plot_ly(df, x = ~playtime_hours, type = "histogram",
            marker = list(color = "#2ecc71")) %>%
      layout(xaxis = list(title = "Playtime (hours)", type = "log"),
             yaxis = list(title = "Count"))
  })

  output$q5_completion <- renderPlotly({
    df <- filtered_data()

    if ("completion_rate" %in% names(df)) {
      df <- df %>% filter(!is.na(completion_rate) & completion_rate > 0)

      plot_ly(df, x = ~completion_rate, y = ~rawg_rating,
              type = "scatter", mode = "markers",
              marker = list(size = 6, opacity = 0.5, color = "#e67e22")) %>%
        layout(xaxis = list(title = "Completion Rate"),
               yaxis = list(title = "RAWG Rating"))
    } else {
      plot_ly() %>% layout(title = "No completion rate data")
    }
  })

  output$q5_category_table <- renderDT({
    df <- filtered_data()

    if ("playtime_category" %in% names(df)) {
      stats <- df %>%
        filter(!is.na(playtime_category)) %>%
        group_by(playtime_category) %>%
        summarise(
          Games = n(),
          Avg_Rating = mean(rawg_rating, na.rm = TRUE),
          Median_Rating = median(rawg_rating, na.rm = TRUE),
          Avg_Playtime = mean(playtime_hours, na.rm = TRUE),
          .groups = "drop"
        )

      datatable(stats, options = list(pageLength = 10, dom = 't'),
                rownames = FALSE) %>%
        formatRound(2:4, 2)
    } else {
      datatable(data.frame(Message = "No playtime category data"))
    }
  })

  # ====================================================================
  # DATA EXPLORER OUTPUTS
  # ====================================================================

  output$explorer_table <- renderDT({
    df <- filtered_data()

    if (!is.null(input$explorer_columns) && length(input$explorer_columns) > 0) {
      df <- df[, input$explorer_columns, drop = FALSE]
    }

    datatable(df,
              options = list(
                pageLength = 25,
                scrollX = TRUE,
                searchHighlight = TRUE,
                dom = 'Bfrtip',
                buttons = c('copy', 'csv', 'excel')
              ),
              filter = "top",
              rownames = FALSE) %>%
      formatRound(which(sapply(df, is.numeric)), 2)
  })

  # Download handlers
  output$download_filtered <- downloadHandler(
    filename = function() {
      paste0("filtered_game_data_", Sys.Date(), ".csv")
    },
    content = function(file) {
      df <- filtered_data()
      if (!is.null(input$explorer_columns) && length(input$explorer_columns) > 0) {
        df <- df[, input$explorer_columns, drop = FALSE]
      }
      write.csv(df, file, row.names = FALSE)
    }
  )

  output$download_all <- downloadHandler(
    filename = function() {
      paste0("all_game_data_", Sys.Date(), ".csv")
    },
    content = function(file) {
      df <- game_data()
      write.csv(df, file, row.names = FALSE)
    }
  )
}

# ============================================================================
# RUN APPLICATION
# ============================================================================

shinyApp(ui = ui, server = server)
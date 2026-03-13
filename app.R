library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)
library(DT)
library(lubridate)
library(scales)
library(bsicons)
library(data.table)

# =========================
# ANDMETE SISSELUGEMINE
# =========================

# väiksemad tabelid mällu
mangud   <- fread(file.path("data", "games.csv"), showProgress = FALSE)
klubid   <- fread(file.path("data", "clubs.csv"), showProgress = FALSE)
mangijad <- fread(file.path("data", "players.csv"), showProgress = FALSE)

# suured failid: ainult failitee
events_file  <- file.path("data", "game_events.csv")
appear_file  <- file.path("data", "appearances.csv")
lineups_file <- file.path("data", "game_lineups.csv")

# headerid + veeruindeksid awk jaoks
# kasutame awk, et shinyapps.io-sse deploymine võtaks võimalikult vähe mälu
events_header  <- names(fread(events_file, nrows = 0, showProgress = FALSE))
appear_header  <- names(fread(appear_file, nrows = 0, showProgress = FALSE))
lineups_header <- names(fread(lineups_file, nrows = 0, showProgress = FALSE))

events_game_id_col <- match("game_id", events_header)
if (is.na(events_game_id_col)) stop("game_events.csv: veerg 'game_id' puudub")

appear_comp_col <- match("competition_id", appear_header)
if (is.na(appear_comp_col)) stop("appearances.csv: veerg 'competition_id' puudub")

lineups_game_id_col <- match("game_id", lineups_header)
if (is.na(lineups_game_id_col)) stop("game_lineups.csv: veerg 'game_id' puudub")

# kuupäev
mangud$date <- as.Date(mangud$date)

# games abiveerud
games_tbl <- mangud %>%
  mutate(
    gd = home_club_goals - away_club_goals,
    result_home = case_when(gd > 0 ~ "W", gd == 0 ~ "D", TRUE ~ "L"),
    result_away = case_when(gd < 0 ~ "W", gd == 0 ~ "D", TRUE ~ "L")
  ) %>%
  mutate(
    game_id = as.character(game_id),
    competition_id = as.character(competition_id),
    season = as.character(season),
    home_club_id = suppressWarnings(as.integer(home_club_id)),
    away_club_id = suppressWarnings(as.integer(away_club_id))
  )

# players.csv ühtlustus
if ("player_id" %in% names(mangijad)) {
  mangijad$player_id <- suppressWarnings(as.integer(mangijad$player_id))
}

# =========================
# VÄRVID / TEEMA
# =========================
COL_W  <- "#16A34A"
COL_D  <- "#64748B"
COL_L  <- "#DC2626"
COL_GF <- "#2563EB"
COL_GA <- "#F97316"

theme_app <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = "#1E3A8A",
  base_font = font_google("Inter")
)

rounded_css <- tags$style(HTML("
  :root { --radius: 18px; }
  .card, .bslib-card { border-radius: var(--radius) !important; }
  .card-header { border-top-left-radius: var(--radius) !important; border-top-right-radius: var(--radius) !important; }
  .form-control, .form-select { border-radius: 14px !important; }
  .btn { border-radius: 999px !important; }
  .nav-tabs .nav-link { border-radius: 999px !important; margin-right: 6px; }
"))

# =========================
# UI
# =========================
ui <- page_sidebar(
  title = "⚽ Jalgpalli statistika dashboard",
  theme = theme_app,
  tags$head(rounded_css),
  
  sidebar = sidebar(
    width = 330,
    
    card(
      class = "shadow-sm",
      style = "background: linear-gradient(135deg,#1E3A8A,#2563EB); color: white; padding: 16px;",
      h4("Projektist", class = "mb-2"),
      p(
        class = "mb-2",
        "See Shiny rakendus võimaldab analüüsida jalgpallimänge, meeskondi ja mängijaid. ",
        "Andmed pärinevad Transfermarkt andmestikust (games, clubs, players, appearances, game_events, game_lineups)."
      ),
      tags$ul(
        style = "margin-bottom:0;",
        tags$li("Mängude ülevaade: vali mäng ja vaata sündmusi"),
        tags$li("Mängu detailis näed ka mõlema meeskonna koosseise"),
        tags$li("Meeskonna vaade: vorm ja väravad ajas"),
        tags$li("Mängijad: top panustajad ja minutid")
      )
    ),
    
    br(),
    
    card(
      class = "shadow-sm",
      style = "background-color:#f3f3f3; padding: 12px;",
      h5("Filtrid", class = "mb-2"),
      selectInput("comp", "Liiga (competition_id)", choices = NULL),
      selectInput("season", "Hooaeg", choices = NULL),
      selectInput("team", "Meeskond", choices = NULL),
      hr(),
      tags$small("Vali liiga, hooaeg ja meeskond. Seejärel kasuta ülal olevaid vahelehti.")
    )
  ),
  
  navset_tab(
    nav_panel(
      "📅 Mängude ülevaade",
      layout_columns(
        col_widths = c(7, 5),
        
        card(
          class = "shadow-sm",
          card_header(tagList("Mängude nimekiri", span(" (vali rida, et näha detaile)", class = "text-muted"))),
          p(
            class = "text-muted",
            "Tabelis on valitud meeskonna mängud valitud hooajal. Klikka ühte rida, et avada detail ja sündmused."
          ),
          DTOutput("games_table")
        ),
        
        card(
          class = "shadow-sm",
          card_header("Mängu detail ja sündmused"),
          uiOutput("match_detail"),
          hr(),
          h5("🏟️ Koosseisud"),
          layout_columns(
            col_widths = c(6, 6),
            
            card(
              class = "shadow-sm",
              card_header("( 🇭 )Kodumeeskond"),
              DTOutput("home_lineup_table")
            ),
            
            card(
              class = "shadow-sm",
              card_header("( 🅰 )Võõrsilmeeskond"),
              DTOutput("away_lineup_table")
            )
          ),
          hr(),
          p(
            class = "text-muted",
            "Timeline näitab sündmusi (nt väravad/kaardid) mänguminuti kaupa. Hover’iga näed kirjeldust."
          ),
          plotlyOutput("events_timeline", height = 320)
        )
      )
    ),
    
    nav_panel(
      "🏟️ Meeskonna vaade",
      layout_columns(
        col_widths = c(12),
        
        card(
          class = "shadow-sm",
          card_header("Kokkuvõte"),
          uiOutput("team_valueboxes")
        ),
        
        layout_columns(
          col_widths = c(6, 6),
          
          card(
            class = "shadow-sm",
            card_header("Vorm (W/D/L) ajas"),
            p(class = "text-muted", "Iga punkt on üks mäng. Värv näitab tulemust meeskonna vaates."),
            plotlyOutput("team_results_plot", height = 360)
          ),
          
          card(
            class = "shadow-sm",
            card_header("Väravad mängus: löödud vs lastud"),
            p(class = "text-muted", "Sinine = löödud (GF), oranž = lastud (GA)."),
            plotlyOutput("team_goals_plot", height = 360)
          )
        )
      )
    ),
    
    nav_panel(
      "👤 Mängijad",
      layout_columns(
        col_widths = c(7, 5),
        
        card(
          class = "shadow-sm",
          card_header("Top mängijad (G+A, minutid)"),
          p(
            class = "text-muted",
            "G+A = väravad + assistid. 'per90' normaliseerib panuse mänguminutite järgi."
          ),
          DTOutput("players_table")
        ),
        
        card(
          class = "shadow-sm",
          card_header("Mängija detail"),
          selectInput("player", "Mängija", choices = NULL),
          uiOutput("player_summary"),
          hr(),
          p(class = "text-muted", "Minutid mängude kaupa (valitud hooaeg)."),
          plotlyOutput("player_minutes_plot", height = 280)
        )
      )
    )
  )
)

# =========================
# SERVER
# =========================
server <- function(input, output, session) {
  
  # cache: vältida sama failiosa korduvat lugemist
  .appear_cache  <- new.env(parent = emptyenv())
  .events_cache  <- new.env(parent = emptyenv())
  .lineups_cache <- new.env(parent = emptyenv())
  
  #
  read_appearances_comp <- function(comp_id) {
    comp_chr <- as.character(comp_id)
    
    if (exists(comp_chr, envir = .appear_cache, inherits = FALSE)) {
      return(get(comp_chr, envir = .appear_cache, inherits = FALSE))
    }
    
    cols <- intersect(
      c(
        "date", "competition_id", "game_id",
        "player_club_id", "player_id", "player_name",
        "minutes_played", "goals", "assists"
      ),
      appear_header
    )
    
    if (.Platform$OS.type == "windows") {
      ap <- fread(appear_file, select = cols, showProgress = FALSE)
    } else {
      cmd <- sprintf(
        "awk -v id=%s 'BEGIN{FS=\",\"} NR==1 || $%d==id {print}' %s",
        shQuote(comp_chr),
        appear_comp_col,
        shQuote(appear_file)
      )
      ap <- fread(cmd = cmd, select = cols, showProgress = FALSE)
    }
    
    if ("competition_id" %in% names(ap)) ap[, competition_id := as.character(competition_id)]
    if ("game_id" %in% names(ap)) ap[, game_id := as.character(game_id)]
    if ("player_id" %in% names(ap)) ap[, player_id := suppressWarnings(as.integer(player_id))]
    if ("date" %in% names(ap)) ap[, date := as.Date(date)]
    
    if ("competition_id" %in% names(ap)) ap <- ap[competition_id == comp_chr]
    
    assign(comp_chr, ap, envir = .appear_cache)
    ap
  }
  
  # sündmuste lugemine võimalikult vähese mäluga
  read_events_game <- function(gid) {
    gid_chr <- as.character(gid)
    
    if (exists(gid_chr, envir = .events_cache, inherits = FALSE)) {
      return(get(gid_chr, envir = .events_cache, inherits = FALSE))
    }
    
    cols <- intersect(
      c("game_id", "club_name", "minute", "type", "description", "date", "player_id"),
      events_header
    )
    
    if (.Platform$OS.type == "windows") {
      ev <- fread(events_file, select = cols, showProgress = FALSE)
    } else {
      cmd <- sprintf(
        "awk -v gid=%s 'BEGIN{FS=\",\"} NR==1 || $%d==gid {print}' %s",
        shQuote(gid_chr),
        events_game_id_col,
        shQuote(events_file)
      )
      ev <- fread(cmd = cmd, select = cols, showProgress = FALSE)
    }
    
    if ("game_id" %in% names(ev)) ev[, game_id := as.character(game_id)]
    if ("player_id" %in% names(ev)) ev[, player_id := suppressWarnings(as.integer(player_id))]
    if ("date" %in% names(ev)) ev[, date := as.Date(date)]
    
    ev <- ev[game_id == gid_chr]
    
    assign(gid_chr, ev, envir = .events_cache)
    ev
  }
  
  # koosseis mängu kohta, valitud ridade lugemine, et võtaks võimalikult vähe RAM-i
  read_lineups_game <- function(gid) {
    gid_chr <- as.character(gid)
    
    if (exists(gid_chr, envir = .lineups_cache, inherits = FALSE)) {
      return(get(gid_chr, envir = .lineups_cache, inherits = FALSE))
    }
    
    cols <- intersect(
      c(
        "date", "game_id", "club_id", "player_id", "player_name",
        "type", "position", "number", "team_captain"
      ),
      lineups_header
    )
    
    if (.Platform$OS.type == "windows") {
      lu <- fread(lineups_file, select = cols, showProgress = FALSE)
    } else {
      cmd <- sprintf(
        "awk -v gid=%s 'BEGIN{FS=\",\"} NR==1 || $%d==gid {print}' %s",
        shQuote(gid_chr),
        lineups_game_id_col,
        shQuote(lineups_file)
      )
      lu <- fread(cmd = cmd, select = cols, showProgress = FALSE)
    }
    
    if ("game_id" %in% names(lu)) lu[, game_id := as.character(game_id)]
    if ("club_id" %in% names(lu)) lu[, club_id := suppressWarnings(as.integer(club_id))]
    if ("player_id" %in% names(lu)) lu[, player_id := suppressWarnings(as.integer(player_id))]
    if ("date" %in% names(lu)) lu[, date := as.Date(date)]
    if ("team_captain" %in% names(lu)) lu[, team_captain := as.integer(team_captain)]
    
    lu <- lu[game_id == gid_chr]
    
    assign(gid_chr, lu, envir = .lineups_cache)
    lu
  }
  
  # rippmenüüd
  session$onFlushed(function() {
    updateSelectInput(
      session, "comp",
      choices = sort(unique(games_tbl$competition_id)),
      selected = sort(unique(games_tbl$competition_id))[1]
    )
  }, once = TRUE)
  
  observeEvent(input$comp, {
    req(input$comp)
    seasons <- games_tbl %>%
      filter(competition_id == as.character(input$comp)) %>%
      pull(season) %>%
      unique() %>%
      sort()
    
    updateSelectInput(session, "season", choices = seasons, selected = tail(seasons, 1))
  }, ignoreInit = TRUE)
  
  observeEvent(list(input$comp, input$season), {
    req(input$comp, input$season)
    
    teams <- games_tbl %>%
      filter(competition_id == as.character(input$comp), season == as.character(input$season)) %>%
      transmute(team = home_club_name) %>%
      bind_rows(
        games_tbl %>%
          filter(competition_id == as.character(input$comp), season == as.character(input$season)) %>%
          transmute(team = away_club_name)
      ) %>%
      distinct() %>%
      arrange(team) %>%
      pull(team)
    
    updateSelectInput(session, "team", choices = teams, selected = teams[1])
  }, ignoreInit = TRUE)
  
  # mängude filtreerimine
  games_filtered <- reactive({
    req(input$comp, input$season, input$team)
    games_tbl %>%
      filter(
        competition_id == as.character(input$comp),
        season == as.character(input$season),
        home_club_name == input$team | away_club_name == input$team
      ) %>%
      arrange(desc(date))
  })
  
  # mängude tabel
  output$games_table <- renderDT({
    df <- games_filtered() %>%
      transmute(
        game_id, date, round,
        home = home_club_name,
        away = away_club_name,
        score = paste0(home_club_goals, " - ", away_club_goals),
        stadium
      )
    
    datatable(
      df,
      selection = "single",
      rownames = FALSE,
      options = list(pageLength = 10, scrollX = TRUE)
    )
  })
  
  selected_game_id <- reactive({
    sel <- input$games_table_rows_selected
    df <- games_filtered()
    if (nrow(df) == 0) return(NULL)
    if (length(sel) == 0) return(df$game_id[1])
    df$game_id[sel[1]]
  })
  
  selected_game_meta <- reactive({
    gid <- selected_game_id()
    req(gid)
    g <- games_tbl %>% filter(game_id == gid) %>% slice(1)
    req(nrow(g) == 1)
    g
  })
  # koosseisude korrastamine
  selected_lineups <- reactive({
    gid <- selected_game_id()
    g <- selected_game_meta()
    req(gid, nrow(g) == 1)
    
    lu <- read_lineups_game(gid) %>% as_tibble()
    validate(need(nrow(lu) > 0, "Selle mängu kohta pole koosseisuandmeid."))
    
    lu %>%
      mutate(
        club_id = suppressWarnings(as.integer(club_id)),
        number_num = suppressWarnings(as.integer(number)),
        type_label = case_when(
          type == "starting_lineup" ~ "Algkoosseis",
          type == "substitutes" ~ "Vahetusmängijad",
          TRUE ~ type
        ),
        captain = if_else(team_captain == 1, "Jah", ""),
        side = case_when(
          club_id == g$home_club_id ~ "home",
          club_id == g$away_club_id ~ "away",
          TRUE ~ "other"
        )
      ) %>%
      filter(side %in% c("home", "away")) %>%
      arrange(side, desc(type == "starting_lineup"), number_num, player_name)
  })
  
  home_lineup <- reactive({
    selected_lineups() %>%
      filter(side == "home") %>%
      transmute(
        `#` = number,
        Mängija = player_name,
        Positsioon = position,
        Roll = type_label,
        Kapten = captain
      )
  })
  
  away_lineup <- reactive({
    selected_lineups() %>%
      filter(side == "away") %>%
      transmute(
        `#` = number,
        Mängija = player_name,
        Positsioon = position,
        Roll = type_label,
        Kapten = captain
      )
  })
  
  # mängudetailide kuvamine
  output$match_detail <- renderUI({
    g <- selected_game_meta()
    
    tags$div(
      tags$h5(paste0(g$home_club_name, " vs ", g$away_club_name)),
      tags$p(strong("Tulemus: "), span(paste0(g$home_club_goals, " - ", g$away_club_goals), class = "fw-semibold")),
      tags$p(strong("Kuupäev: "), as.character(g$date), " • ", strong("Voor: "), g$round),
      tags$p(strong("Staadion: "), g$stadium, " • ", strong("Kohtunik: "), g$referee),
      tags$p(strong("Allikas: "), tags$a(href = g$url, target = "_blank", "Transfermarkt link"))
    )
  })
  
  output$home_lineup_table <- renderDT({
    df <- home_lineup()
    validate(need(nrow(df) > 0, "Kodumeeskonna koosseisu ei leitud."))
    
    datatable(
      df,
      rownames = FALSE,
      options = list(
        dom = "t",
        paging = FALSE,
        ordering = FALSE,
        scrollX = TRUE
      )
    )
  })
  
  output$away_lineup_table <- renderDT({
    df <- away_lineup()
    validate(need(nrow(df) > 0, "Võõrsilmeeskonna koosseisu ei leitud."))
    
    datatable(
      df,
      rownames = FALSE,
      options = list(
        dom = "t",
        paging = FALSE,
        ordering = FALSE,
        scrollX = TRUE
      )
    )
  })
  
  # mängusündmused
  output$events_timeline <- renderPlotly({
    gid <- selected_game_id()
    req(gid)
    
    ev <- read_events_game(gid) %>% as_tibble()
    validate(need(nrow(ev) > 0, "Selle mängu kohta pole sündmusi (game_events) tabelis."))
    
    if ("player_id" %in% names(ev) && "player_id" %in% names(mangijad)) {
      if ("name" %in% names(mangijad)) {
        lookup <- mangijad %>% transmute(player_id = as.integer(player_id), player_name = name)
      } else if ("player_name" %in% names(mangijad)) {
        lookup <- mangijad %>% transmute(player_id = as.integer(player_id), player_name = player_name)
      } else {
        lookup <- tibble(player_id = integer(), player_name = character())
      }
      
      ev <- ev %>%
        mutate(player_id = suppressWarnings(as.integer(player_id))) %>%
        left_join(lookup, by = "player_id")
    } else {
      ev$player_name <- NA_character_
    }
    
    ev2 <- ev %>%
      mutate(minute = suppressWarnings(as.numeric(minute))) %>%
      filter(!is.na(minute)) %>%
      arrange(minute)
    
    p <- ggplot(
      ev2,
      aes(
        x = minute,
        y = club_name,
        text = paste0(
          "<b>", club_name, "</b>",
          ifelse(!is.na(player_name) & player_name != "", paste0("<br><b>Mängija:</b> ", player_name), ""),
          "<br><b>Minut:</b> ", minute,
          "<br><b>Tüüp:</b> ", type,
          ifelse(!is.na(description) & description != "", paste0("<br>", description), "")
        )
      )
    ) +
      geom_point(color = COL_GF, alpha = 0.85, size = 2.4) +
      labs(x = "Mänguminut", y = NULL) +
      theme_minimal(base_size = 12)
    
    ggplotly(p, tooltip = "text") %>% config(displayModeBar = FALSE)
  })
  
  # tiimi mängude filtreerimine
  team_games <- reactive({
    df <- games_filtered()
    team <- input$team
    
    df %>%
      mutate(
        team_result = case_when(
          home_club_name == team ~ result_home,
          away_club_name == team ~ result_away,
          TRUE ~ NA_character_
        ),
        gf = if_else(home_club_name == team, home_club_goals, away_club_goals),
        ga = if_else(home_club_name == team, away_club_goals, home_club_goals)
      ) %>%
      arrange(date)
  })
  
  # kokkuvõte
  output$team_valueboxes <- renderUI({
    df <- team_games()
    req(nrow(df) > 0)
    
    w <- sum(df$team_result == "W", na.rm = TRUE)
    d <- sum(df$team_result == "D", na.rm = TRUE)
    l <- sum(df$team_result == "L", na.rm = TRUE)
    gf <- sum(df$gf, na.rm = TRUE)
    ga <- sum(df$ga, na.rm = TRUE)
    
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box("Võidud (W)", w, showcase = bsicons::bs_icon("trophy"), theme_color = "success"),
      value_box("Viigid (D)", d, showcase = bsicons::bs_icon("dash"), theme_color = "secondary"),
      value_box("Kaotused (L)", l, showcase = bsicons::bs_icon("x-circle"), theme_color = "danger"),
      value_box("Väravad (GF-GA) (löödud-lastud)", paste0(gf, " - ", ga), showcase = bsicons::bs_icon("graph-up"), theme_color = "primary")
    )
  })
  
  output$team_results_plot <- renderPlotly({
    df <- team_games()
    validate(need(nrow(df) > 0, "Pole mänge selle valiku jaoks."))
    
    df2 <- df %>%
      mutate(
        y = 1,
        tooltip = paste0(
          "<b>", home_club_name, "</b> vs <b>", away_club_name, "</b>",
          "<br><b>Kuupäev:</b> ", date,
          "<br><b>Tulemus:</b> ", home_club_goals, "-", away_club_goals,
          "<br><b>Meeskonna tulemus:</b> ", team_result
        )
      )
    
    p <- ggplot(df2, aes(x = date, y = y, text = tooltip)) +
      geom_point(aes(color = team_result), size = 3.2, alpha = 0.95) +
      scale_color_manual(values = c(W = COL_W, D = COL_D, L = COL_L)) +
      scale_y_continuous(breaks = NULL) +
      labs(x = NULL, y = NULL, color = "Tulemus") +
      theme_minimal(base_size = 12) +
      theme(panel.grid.major.y = element_blank())
    
    ggplotly(p, tooltip = "text") %>% config(displayModeBar = FALSE)
  })
  
  output$team_goals_plot <- renderPlotly({
    df <- team_games()
    validate(need(nrow(df) > 0, "Pole mänge selle valiku jaoks."))
    
    p <- ggplot(df, aes(x = date)) +
      geom_line(aes(y = gf, text = paste0("GF: ", gf)), color = COL_GF, linewidth = 1.0) +
      geom_point(aes(y = gf, text = paste0("GF: ", gf)), color = COL_GF, size = 2.0) +
      geom_line(aes(y = ga, text = paste0("GA: ", ga)), color = COL_GA, linewidth = 1.0) +
      geom_point(aes(y = ga, text = paste0("GA: ", ga)), color = COL_GA, size = 2.0) +
      labs(x = NULL, y = "Väravad mängus") +
      theme_minimal(base_size = 12)
    
    ggplotly(p) %>% config(displayModeBar = FALSE)
  })
  
  # mängijate filtreerimine
  players_filtered <- reactive({
    req(input$comp, input$season, input$team)
    
    club_ids <- games_tbl %>%
      filter(
        competition_id == as.character(input$comp),
        season == as.character(input$season)
      ) %>%
      filter(home_club_name == input$team | away_club_name == input$team) %>%
      transmute(id = if_else(home_club_name == input$team, home_club_id, away_club_id)) %>%
      distinct() %>%
      pull(id)
    
    ap0 <- read_appearances_comp(input$comp) %>% as_tibble()
    
    ap0 <- ap0 %>%
      mutate(
        game_id = as.character(game_id),
        competition_id = as.character(competition_id)
      )
    
    ap0 %>%
      inner_join(games_tbl %>% select(game_id, season), by = "game_id") %>%
      filter(season == as.character(input$season), player_club_id %in% club_ids)
  })
  
  output$players_table <- renderDT({
    ap <- players_filtered()
    validate(need(nrow(ap) > 0, "Selle valiku jaoks ei leitud appearances-andmeid."))
    
    summ <- ap %>%
      group_by(player_id, player_name) %>%
      summarise(
        minutes = sum(minutes_played, na.rm = TRUE),
        goals = sum(goals, na.rm = TRUE),
        assists = sum(assists, na.rm = TRUE),
        g_a = goals + assists,
        per90 = 90 * g_a / pmax(minutes, 1),
        .groups = "drop"
      ) %>%
      arrange(desc(g_a), desc(minutes)) %>%
      slice_head(n = 25)
    
    datatable(
      summ,
      selection = "single",
      rownames = FALSE,
      options = list(pageLength = 10, scrollX = TRUE)
    )
  })
  
  observeEvent(players_filtered(), {
    ap <- players_filtered()
    
    ch <- ap %>%
      distinct(player_id, player_name) %>%
      arrange(player_name)
    
    validate(need(nrow(ch) > 0, "Selle valiku jaoks ei leitud mängijaid."))
    
    updateSelectInput(
      session,
      "player",
      choices = setNames(ch$player_id, ch$player_name),
      selected = ch$player_id[1]
    )
  }, ignoreInit = FALSE)
  
  output$player_summary <- renderUI({
    req(input$player)
    pid <- as.integer(input$player)
    
    ap <- players_filtered() %>% filter(player_id == pid)
    validate(need(nrow(ap) > 0, "Mängija kohta pole andmeid."))
    
    minutes <- sum(ap$minutes_played, na.rm = TRUE)
    goals <- sum(ap$goals, na.rm = TRUE)
    assists <- sum(ap$assists, na.rm = TRUE)
    
    tags$div(
      tags$h5(ap$player_name[1]),
      tags$p(strong("Minutid: "), minutes),
      tags$p(strong("Väravad: "), goals),
      tags$p(strong("Väravasöödud: "), assists),
      tags$p(
        strong("Väravad + väravasöödud 90 min jooksul: "),
        round(90 * (goals + assists) / pmax(minutes, 1), 2)
      )
    )
  })
  
  output$player_minutes_plot <- renderPlotly({
    req(input$player)
    pid <- as.integer(input$player)
    
    ap <- players_filtered() %>%
      filter(player_id == pid) %>%
      arrange(date)
    
    validate(need(nrow(ap) > 0, "Mängija kohta pole minuteid."))
    
    p <- ggplot(
      ap,
      aes(
        x = date,
        y = minutes_played,
        text = paste0("<b>", player_name, "</b><br>", date, "<br>Minutid: ", minutes_played)
      )
    ) +
      geom_col(fill = COL_GF, alpha = 0.85) +
      labs(x = NULL, y = "Minutid") +
      theme_minimal(base_size = 12)
    
    ggplotly(p, tooltip = "text") %>% config(displayModeBar = FALSE)
  })
}

shinyApp(ui, server)
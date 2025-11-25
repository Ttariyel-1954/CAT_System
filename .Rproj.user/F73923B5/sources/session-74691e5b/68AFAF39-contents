# ============================================================================
# CAT SYSTEM - KOMPAKT VERSİYA (Scroll yoxdur!)
# ============================================================================

library(shiny)
library(shinyjs)
library(plotly)
library(DT)
library(openxlsx)
library(RSQLite)
library(dplyr)
library(catR)

# ============================================================================
# SETTINGS
# ============================================================================

CAT_SETTINGS <- list(
  initial_theta = 0.0,
  initial_se = 2.0,
  max_items = 15,
  target_se = 0.3,
  max_time_seconds = 180,  # 3 dəqiqə
  db_path = "cat_local.db"
)

SCORE_SCALING <- list(
  mean = 500,
  sd = 100,
  min = 200,
  max = 800
)

SCHOOLS <- list(
  liseylər = c(
    "Bakı Avropa Liseyı",
    "Tərtər Respublika Liseyı",
    "Gəncə Humanitar Liseyı",
    "Şəki Respublika Liseyı",
    "Sumqayıt Fizika-Riyaziyyat Liseyı"
  ),
  gimnaziyalar = c(
    "134 nömrəli Bakı şəhər Gimnaziyası",
    "Nəsimi rayonu 7 nömrəli Gimnaziya",
    "Yasamal rayonu 23 nömrəli Gimnaziya",
    "Gəncə şəhər 12 nömrəli Gimnaziya",
    "Mingəçevir şəhər 5 nömrəli Gimnaziya"
  )
)

# ============================================================================
# DATABASE FUNCTIONS (Eyni qalır)
# ============================================================================

init_database <- function() {
  con <- dbConnect(SQLite(), CAT_SETTINGS$db_path)
  
  dbExecute(con, "CREATE TABLE IF NOT EXISTS items (
    item_id INTEGER PRIMARY KEY AUTOINCREMENT,
    question_id INTEGER,
    question_text TEXT NOT NULL,
    option_1 TEXT NOT NULL,
    option_2 TEXT NOT NULL,
    option_3 TEXT,
    option_4 TEXT,
    correct_answer TEXT NOT NULL,
    difficulty REAL NOT NULL,
    discrimination REAL NOT NULL,
    guessing REAL DEFAULT 0.25,
    difficulty_level TEXT,
    image_file TEXT
  )")
  
  dbExecute(con, "CREATE TABLE IF NOT EXISTS test_sessions (
    session_id INTEGER PRIMARY KEY AUTOINCREMENT,
    student_code TEXT NOT NULL,
    student_name TEXT,
    school_name TEXT,
    grade_level INTEGER,
    start_time TEXT,
    end_time TEXT,
    initial_theta REAL,
    final_theta REAL,
    final_se REAL,
    total_items INTEGER,
    correct_items INTEGER,
    is_completed INTEGER DEFAULT 0
  )")
  
  dbExecute(con, "CREATE TABLE IF NOT EXISTS responses (
    response_id INTEGER PRIMARY KEY AUTOINCREMENT,
    session_id INTEGER,
    item_id INTEGER,
    item_position INTEGER,
    selected_answer TEXT,
    is_correct INTEGER,
    theta_before REAL,
    theta_after REAL,
    se_before REAL,
    se_after REAL,
    timestamp TEXT
  )")
  
  dbDisconnect(con)
}

load_excel_to_db <- function() {
  if (!file.exists("data/raw/Tam_baza_5.xlsx")) return(FALSE)
  
  con <- dbConnect(SQLite(), CAT_SETTINGS$db_path)
  count <- dbGetQuery(con, "SELECT COUNT(*) as n FROM items")$n
  
  if (count > 0) {
    dbDisconnect(con)
    cat("✅", count, "sual\n")
    return(TRUE)
  }
  
  items_raw <- read.xlsx("data/raw/Tam_baza_5.xlsx", sheet = 1)
  
  items_clean <- items_raw %>%
    mutate(
      difficulty_level = case_when(
        b < -1.5 ~ "Çox_Asan",
        b >= -1.5 & b < -0.5 ~ "Asan",
        b >= -0.5 & b <= 0.5 ~ "Orta",
        b > 0.5 & b <= 1.5 ~ "Çətin",
        b > 1.5 ~ "Çox_çətin",
        TRUE ~ "Orta"
      ),
      question_id = row_number()
    ) %>%
    select(
      question_id,
      question_text = Question,
      option_1 = Option.1,
      option_2 = Option.2,
      option_3 = Option.3,
      option_4 = Option.4,
      correct_answer = Answer,
      difficulty = b,
      discrimination = a,
      guessing = c,
      difficulty_level,
      image_file = Şəkil
    )
  
  dbWriteTable(con, "items", items_clean, append = TRUE, row.names = FALSE)
  cat("✅", nrow(items_clean), "sual\n")
  dbDisconnect(con)
  return(TRUE)
}

get_all_items <- function() {
  con <- dbConnect(SQLite(), CAT_SETTINGS$db_path)
  items <- dbReadTable(con, "items")
  dbDisconnect(con)
  return(items)
}

create_session <- function(student_code, student_name, school, grade) {
  con <- dbConnect(SQLite(), CAT_SETTINGS$db_path)
  
  dbExecute(con, "
    INSERT INTO test_sessions (
      student_code, student_name, school_name, grade_level,
      start_time, initial_theta
    ) VALUES (?, ?, ?, ?, ?, ?)
  ", params = list(
    student_code,
    student_name,
    school,
    as.integer(grade),
    as.character(Sys.time()),
    CAT_SETTINGS$initial_theta
  ))
  
  session_id <- dbGetQuery(con, "SELECT last_insert_rowid() as id")$id
  dbDisconnect(con)
  return(session_id)
}

save_response <- function(session_id, item_id, position, answer, is_correct,
                          theta_before, theta_after, se_before, se_after) {
  con <- dbConnect(SQLite(), CAT_SETTINGS$db_path)
  
  dbExecute(con, "
    INSERT INTO responses (
      session_id, item_id, item_position, selected_answer, is_correct,
      theta_before, theta_after, se_before, se_after, timestamp
    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
  ", params = list(
    session_id, item_id, position, answer, as.integer(is_correct),
    theta_before, theta_after, se_before, se_after, as.character(Sys.time())
  ))
  
  dbDisconnect(con)
}

update_session <- function(session_id, final_theta, final_se, total, correct) {
  con <- dbConnect(SQLite(), CAT_SETTINGS$db_path)
  
  dbExecute(con, "
    UPDATE test_sessions 
    SET end_time = ?, final_theta = ?, final_se = ?,
        total_items = ?, correct_items = ?, is_completed = 1
    WHERE session_id = ?
  ", params = list(
    as.character(Sys.time()),
    final_theta,
    final_se,
    total,
    correct,
    session_id
  ))
  
  dbDisconnect(con)
}

get_session_responses <- function(session_id) {
  con <- dbConnect(SQLite(), CAT_SETTINGS$db_path)
  
  responses <- dbGetQuery(con, "
    SELECT r.*, i.difficulty, i.discrimination, i.guessing, i.difficulty_level
    FROM responses r
    JOIN items i ON r.item_id = i.item_id
    WHERE r.session_id = ?
    ORDER BY r.item_position
  ", params = list(session_id))
  
  dbDisconnect(con)
  return(responses)
}

get_session_info <- function(session_id) {
  con <- dbConnect(SQLite(), CAT_SETTINGS$db_path)
  session_info <- dbGetQuery(con, "
    SELECT * FROM test_sessions WHERE session_id = ?
  ", params = list(session_id))
  dbDisconnect(con)
  return(session_info)
}

# ============================================================================
# CAT ALGORITHM (Eyni)
# ============================================================================

initialize_cat <- function(student_code, student_name, school, grade) {
  all_items <- get_all_items()
  
  first_item <- all_items %>%
    filter(difficulty_level == "Orta") %>%
    sample_n(min(1, n()))
  
  if (nrow(first_item) == 0) {
    first_item <- all_items %>%
      arrange(abs(difficulty)) %>%
      slice(1)
  }
  
  session_id <- create_session(student_code, student_name, school, grade)
  
  list(
    session_id = session_id,
    theta = CAT_SETTINGS$initial_theta,
    se = CAT_SETTINGS$initial_se,
    item_number = 0,
    max_items = CAT_SETTINGS$max_items,
    administered = integer(0),
    responses = data.frame(),
    current_item = first_item,
    next_item = NULL,
    all_items = all_items,
    finished = FALSE,
    answer_submitted = FALSE
  )
}

process_answer_and_prepare_next <- function(state, answer) {
  item <- state$current_item
  is_correct <- (answer == item$correct_answer)
  theta_before <- state$theta
  se_before <- state$se
  
  new_resp <- data.frame(
    item_id = item$item_id,
    difficulty = item$difficulty,
    discrimination = item$discrimination,
    guessing = item$guessing,
    is_correct = is_correct
  )
  
  state$responses <- rbind(state$responses, new_resp)
  state$administered <- c(state$administered, item$item_id)
  state$item_number <- state$item_number + 1
  
  if (nrow(state$responses) > 0) {
    item_matrix <- as.matrix(state$responses[, c("discrimination", "difficulty", "guessing")])
    response_vector <- as.numeric(state$responses$is_correct)
    
    theta_result <- tryCatch({
      thetaEst(item_matrix, response_vector, method = "EAP")
    }, error = function(e) {
      p <- mean(response_vector)
      if (p <= 0.01) p <- 0.01
      if (p >= 0.99) p <- 0.99
      list(theta = log(p / (1 - p)), se = 2 / sqrt(length(response_vector)))
    })
    
    state$theta <- as.numeric(theta_result$theta)
    state$se <- as.numeric(theta_result$se)
  }
  
  save_response(
    state$session_id,
    item$item_id,
    state$item_number,
    answer,
    is_correct,
    theta_before,
    state$theta,
    se_before,
    state$se
  )
  
  state$answer_submitted <- TRUE
  
  if (state$item_number >= state$max_items || state$se <= CAT_SETTINGS$target_se) {
    state$finished <- TRUE
    total <- state$item_number
    correct <- sum(state$responses$is_correct)
    update_session(state$session_id, state$theta, state$se, total, correct)
  } else {
    available <- state$all_items %>%
      filter(!item_id %in% state$administered)
    
    if (nrow(available) > 0) {
      state$next_item <- available %>%
        mutate(dist = abs(difficulty - state$theta)) %>%
        arrange(dist) %>%
        slice(1)
    } else {
      state$finished <- TRUE
    }
  }
  
  return(state)
}

calculate_results <- function(session_id) {
  responses <- get_session_responses(session_id)
  if (nrow(responses) == 0) return(NULL)
  
  final_theta <- responses$theta_after[nrow(responses)]
  final_se <- responses$se_after[nrow(responses)]
  total <- nrow(responses)
  correct <- sum(responses$is_correct)
  accuracy <- round((correct / total) * 100, 1)
  
  scaled_score <- round(SCORE_SCALING$mean + (final_theta * SCORE_SCALING$sd))
  scaled_score <- max(SCORE_SCALING$min, min(SCORE_SCALING$max, scaled_score))
  
  performance <- case_when(
    final_theta < -1.0 ~ "Əsas Səviyyədən Aşağı",
    final_theta >= -1.0 & final_theta < 0.0 ~ "Əsas Səviyyə",
    final_theta >= 0.0 & final_theta < 1.0 ~ "Yetərli",
    final_theta >= 1.0 ~ "Qabaqcıl"
  )
  
  perf_color <- case_when(
    final_theta < -1.0 ~ "#e53e3e",
    final_theta >= -1.0 & final_theta < 0.0 ~ "#ed8936",
    final_theta >= 0.0 & final_theta < 1.0 ~ "#48bb78",
    final_theta >= 1.0 ~ "#4299e1"
  )
  
  diff_perf <- responses %>%
    group_by(difficulty_level) %>%
    summarise(
      total = n(),
      correct = sum(is_correct),
      .groups = "drop"
    ) %>%
    mutate(percentage = round((correct / total) * 100, 1))
  
  list(
    theta = round(final_theta, 3),
    se = round(final_se, 3),
    total_items = total,
    correct_items = correct,
    accuracy = accuracy,
    scaled_score_200 = scaled_score,
    performance_level = performance,
    performance_color = perf_color,
    difficulty_performance = diff_perf
  )
}

# ============================================================================
# UI - KOMPAKT DİZAYN
# ============================================================================

ui <- fluidPage(
  useShinyjs(),
  
  tags$head(
    tags$style(HTML("
      body {
        background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
        font-size: 18px;
        margin: 0;
        padding: 10px;
        font-family: 'Segoe UI', Tahoma, sans-serif;
        overflow-x: hidden;
      }
      
      .main-box {
        background: white;
        padding: 25px;
        border-radius: 20px;
        box-shadow: 0 10px 30px rgba(0,0,0,0.3);
        margin: 15px auto;
        max-width: 1200px;
      }
      
      .timer-box {
        position: fixed;
        top: 15px;
        right: 15px;
        background: linear-gradient(135deg, #f39c12, #e67e22);
        color: white;
        padding: 12px 20px;
        border-radius: 12px;
        z-index: 1000;
        font-size: 24px;
        font-weight: bold;
        min-width: 140px;
        text-align: center;
        box-shadow: 0 8px 20px rgba(0,0,0,0.3);
      }
      
      .timer-box.warning {
        background: linear-gradient(135deg, #e74c3c, #c0392b);
        animation: pulse 1s infinite;
      }
      
      @keyframes pulse {
        0%, 100% { transform: scale(1); }
        50% { transform: scale(1.05); }
      }
      
      .login-header h1 {
        background: linear-gradient(135deg, #667eea, #764ba2);
        -webkit-background-clip: text;
        -webkit-text-fill-color: transparent;
        font-size: 2.2em;
        text-align: center;
        margin-bottom: 8px;
      }
      
      .login-header p {
        color: #64748b;
        font-size: 0.95em;
        text-align: center;
        margin-bottom: 20px;
      }
      
      .form-group {
        margin-bottom: 12px;
      }
      
      .form-group label {
        display: block;
        font-weight: 600;
        margin-bottom: 5px;
        color: #1e293b;
        font-size: 0.9em;
      }
      
      .form-group input, .form-group select {
        width: 100%;
        padding: 10px;
        border: 2px solid #e2e8f0;
        border-radius: 8px;
        font-size: 0.95em;
      }
      
      .student-info {
        background: #d4edda;
        padding: 12px;
        border-radius: 8px;
        margin-bottom: 15px;
      }
      
      .student-info p {
        font-size: 16px;
        margin: 0;
        color: #155724;
      }
      
      .progress-section {
        background: linear-gradient(135deg, #f8f9fa, #e9ecef);
        padding: 12px;
        border-radius: 10px;
        margin-bottom: 15px;
      }
      
      .progress-stats {
        display: grid;
        grid-template-columns: repeat(3, 1fr);
        gap: 10px;
        margin-bottom: 10px;
      }
      
      .stat-box {
        text-align: center;
        padding: 8px;
        background: white;
        border-radius: 8px;
        box-shadow: 0 2px 6px rgba(0,0,0,0.1);
      }
      
      .stat-value {
        font-size: 1.5em;
        font-weight: 800;
        background: linear-gradient(135deg, #667eea, #764ba2);
        -webkit-background-clip: text;
        -webkit-text-fill-color: transparent;
      }
      
      .stat-label {
        font-size: 0.7em;
        color: #64748b;
        text-transform: uppercase;
        font-weight: 700;
        margin-top: 3px;
      }
      
      .progress-bar-outer {
        height: 10px;
        background: #e2e8f0;
        border-radius: 10px;
        overflow: hidden;
      }
      
      .progress-bar-inner {
        height: 100%;
        background: linear-gradient(135deg, #667eea, #764ba2);
        transition: width 0.6s ease;
      }
      
      .question-text {
        font-size: 20px;
        font-weight: bold;
        color: #2c3e50;
        margin-bottom: 15px;
        line-height: 1.5;
      }
      
      .answer-grid {
        display: grid;
        grid-template-columns: repeat(2, 1fr);
        gap: 10px;
        margin: 15px 0;
      }
      
      .custom-radio-card {
        display: flex;
        align-items: center;
        background: #f8f9fa;
        color: #2c3e50;
        border: 3px solid #e2e8f0;
        border-radius: 12px;
        padding: 12px 20px;
        cursor: pointer;
        font-size: 17px;
        font-weight: 500;
        min-height: 55px;
        transition: all 0.3s ease;
      }
      
      .custom-radio-card:hover {
        border-color: #667eea;
        background: #e8eef9;
        transform: translateY(-1px);
        box-shadow: 0 4px 12px rgba(102, 126, 234, 0.3);
      }
      
      .custom-radio-card input[type='radio'] {
        width: 22px;
        height: 22px;
        margin-right: 12px;
        cursor: pointer;
        flex-shrink: 0;
        accent-color: #667eea;
      }
      
      .custom-radio-card:has(input:checked) {
        border-color: #00a65a;
        background: linear-gradient(135deg, #d4edda, #c3e6cb);
        color: #155724;
        font-weight: 700;
        box-shadow: 0 6px 20px rgba(0, 166, 90, 0.4);
      }
      
      .custom-radio-card:has(input:checked) input[type='radio'] {
        accent-color: #00a65a;
      }
      
      .btn-submit {
        background: linear-gradient(135deg, #667eea, #764ba2);
        color: white;
        font-size: 20px;
        padding: 14px 35px;
        border: none;
        border-radius: 12px;
        font-weight: bold;
        width: 48%;
        cursor: pointer;
        margin-top: 20px;
        transition: all 0.3s ease;
      }
      
      .btn-submit:hover {
        transform: translateY(-2px);
        box-shadow: 0 6px 15px rgba(102, 126, 234, 0.4);
      }
      
      .btn-next {
        background: linear-gradient(135deg, #00a65a, #008d4c);
        color: white;
        font-size: 20px;
        padding: 14px 35px;
        border: none;
        border-radius: 12px;
        font-weight: bold;
        width: 48%;
        cursor: pointer;
        margin-top: 20px;
        transition: all 0.3s ease;
      }
      
      .btn-next:hover {
        transform: translateY(-2px);
        box-shadow: 0 6px 15px rgba(0, 166, 90, 0.4);
      }
      
      .button-row {
        display: flex;
        gap: 4%;
      }
      
      .results-header {
        text-align: center;
        margin-bottom: 20px;
      }
      
      .results-header h2 {
        font-size: 32px;
        color: #667eea;
        margin-bottom: 8px;
      }
      
      .performance-badge {
        display: inline-block;
        padding: 8px 25px;
        border-radius: 40px;
        font-size: 1.1em;
        font-weight: bold;
        color: white;
        margin: 8px 0;
      }
      
      .results-grid {
        display: grid;
        grid-template-columns: repeat(4, 1fr);
        gap: 12px;
        margin: 20px 0;
      }
      
      .result-card {
        padding: 10px;
        text-align: center;
        border-radius: 12px;
        color: white;
        box-shadow: 0 4px 12px rgba(0,0,0,0.2);
      }
      
      .result-card h3 {
        margin: 0 0 6px 0;
        font-size: 0.75em;
        text-transform: uppercase;
        opacity: 0.9;
      }
      
      .big-number {
        font-size: 1.9em;
        font-weight: bold;
        margin: 6px 0;
      }
      
      .section-title {
        font-size: 1.3em;
        color: #1e293b;
        font-weight: 700;
        margin: 20px 0 12px 0;
        padding-bottom: 8px;
        border-bottom: 3px solid #667eea;
      }
      
      .chart-container {
        background: white;
        padding: 15px;
        border-radius: 12px;
        box-shadow: 0 3px 10px rgba(0,0,0,0.1);
        margin-bottom: 15px;
      }
      
      .table-container {
        background: white;
        padding: 18px;
        border-radius: 12px;
        box-shadow: 0 3px 10px rgba(0,0,0,0.1);
        margin: 15px 0;
      }
    "))
  ),
  
  uiOutput("main_content")
)

# ============================================================================
# SERVER
# ============================================================================

server <- function(input, output, session) {
  
  init_database()
  load_excel_to_db()
  
  rv <- reactiveValues(
    screen = "login",
    cat_state = NULL,
    student_name = "",
    school = "",
    grade = "",
    current_answer = NULL
  )
  
  # TIMER - 180 saniyə
  timeLeft <- reactiveVal(CAT_SETTINGS$max_time_seconds)
  
  observe({
    invalidateLater(1000, session)
    
    isolate({
      newTime <- timeLeft() - 1
      if (newTime >= 0) {
        timeLeft(newTime)
      } else {
        if (!is.null(rv$cat_state) && !rv$cat_state$finished) {
          rv$cat_state$finished <- TRUE
          total <- rv$cat_state$item_number
          correct <- if(nrow(rv$cat_state$responses) > 0) sum(rv$cat_state$responses$is_correct) else 0
          update_session(rv$cat_state$session_id, rv$cat_state$theta, rv$cat_state$se, total, correct)
          rv$screen <- "results"
        }
      }
    })
  })
  
  output$timer_display <- renderText({
    mins <- floor(timeLeft() / 60)
    secs <- timeLeft() %% 60
    paste0("⏱️ ", sprintf("%02d", mins), ":", sprintf("%02d", secs))
  })
  
  output$main_content <- renderUI({
    if (rv$screen == "login") {
      render_login()
    } else if (rv$screen == "test") {
      render_test()
    } else if (rv$screen == "results") {
      render_results()
    }
  })
  
  render_login <- function() {
    school_choices <- c(
      "Seçin..." = "",
      "LISEYLƏR" = "",
      setNames(SCHOOLS$liseylər, SCHOOLS$liseylər),
      "GİMNAZİYALAR" = "",
      setNames(SCHOOLS$gimnaziyalar, SCHOOLS$gimnaziyalar)
    )
    
    tags$div(
      class = "main-box",
      div(
        class = "login-header",
        h1("🎓 CAT System"),
        p("Computer Adaptive Testing")
      ),
      div(
        class = "form-group",
        tags$label("👤 Ad və Soyad"),
        textInput("student_name", NULL, placeholder = "Ayşən Məmmədova")
      ),
      div(
        class = "form-group",
        tags$label("🏫 Məktəb"),
        selectInput("school", NULL, choices = school_choices)
      ),
      div(
        class = "form-group",
        tags$label("📚 Sinif"),
        selectInput("grade", NULL, choices = c("Seçin..." = "", "V-A", "V-B", "VI-A", "VI-B", "VII-A", "VII-B"))
      ),
      div(
        class = "form-group",
        tags$label("🆔 Kod"),
        textInput("student_code", NULL, placeholder = "EDU2025001")
      ),
      actionButton("start_test", "🚀 İMTAHANA BAŞLA", class = "btn-next", style = "width:100%;")
    )
  }
  
  observeEvent(input$start_test, {
    req(input$student_name, input$school, input$grade, input$student_code)
    
    if (nchar(input$student_name) < 3 || input$school == "" || input$grade == "" || nchar(input$student_code) < 3) {
      showNotification("❌ Bütün məlumatları doldurun!", type = "error")
      return()
    }
    
    rv$student_name <- input$student_name
    rv$school <- input$school
    rv$grade <- input$grade
    rv$cat_state <- initialize_cat(input$student_code, input$student_name, input$school, input$grade)
    timeLeft(CAT_SETTINGS$max_time_seconds)
    
    rv$screen <- "test"
  })
  
  render_test <- function() {
    req(rv$cat_state)
    
    state <- rv$cat_state
    item <- state$current_item
    progress_pct <- (state$item_number / state$max_items) * 100
    
    options <- c(item$option_1, item$option_2, item$option_3, item$option_4)
    options <- options[!is.na(options)]
    
    timer_class <- if(!is.null(timeLeft()) && timeLeft() <= 30) "timer-box warning" else "timer-box"
    
    tagList(
      div(id = "timer", class = timer_class, textOutput("timer_display")),
      
      tags$div(
        class = "main-box",
        tags$h2("📝 KOMPÜTER ADAPTİV İMTAHAN", style = "text-align:center; color:#3c8dbc; margin-bottom:15px; font-size:28px;"),
        
        div(
          class = "student-info",
          tags$p(paste0("👤 ", rv$student_name, " | 🏫 ", rv$school, " | 📚 ", rv$grade))
        ),
        
        div(
          class = "progress-section",
          div(
            class = "progress-stats",
            div(class = "stat-box",
                div(class = "stat-value", paste0(state$item_number + 1, "/", state$max_items)),
                div(class = "stat-label", "SUAL")),
            div(class = "stat-box",
                div(class = "stat-value", round(state$theta, 2)),
                div(class = "stat-label", "θ")),
            div(class = "stat-box",
                div(class = "stat-value", round(state$se, 2)),
                div(class = "stat-label", "SE"))
          ),
          div(class = "progress-bar-outer",
              div(class = "progress-bar-inner", style = paste0("width:", progress_pct, "%;")))
        ),
        
        tags$hr(style = "border-top:2px solid #3c8dbc; margin:20px 0;"),
        
        div(class = "question-text", HTML(item$question_text)),
        
        if (!is.na(item$image_file)) {
          div(style = "text-align:center; margin:12px 0;",
              img(src = paste0("images/", item$image_file),
                  style = "max-width:100%; max-height:200px; border-radius:10px; box-shadow: 0 3px 10px rgba(0,0,0,0.15);"))
        },
        
        tags$div(
          tags$h4("Cavabınızı seçin:", style = "margin-bottom: 12px; color: #2c3e50; font-size:18px;"),
          tags$div(
            class = "answer-grid",
            lapply(seq_along(options), function(i) {
              opt <- options[i]
              tags$label(
                class = "custom-radio-card",
                tags$input(
                  type = "radio",
                  name = "answer",
                  value = opt,
                  checked = if(!is.null(rv$current_answer) && rv$current_answer == opt) "checked" else NULL,
                  onclick = sprintf("Shiny.setInputValue('answer', '%s', {priority: 'event'});", opt)
                ),
                opt
              )
            })
          )
        ),
        
        div(
          class = "button-row",
          actionButton("submit_answer", "✅ TƏSDİQ ET", class = "btn-submit"),
          actionButton("next_question", "➡️ NÖVBƏTİ", class = "btn-next")
        )
      )
    )
  }
  
  observeEvent(input$submit_answer, {
    req(rv$cat_state, input$answer)
    
    if (rv$cat_state$answer_submitted) {
      showNotification("❌ Cavab artıq təsdiqlənib!", type = "warning")
      return()
    }
    
    rv$current_answer <- input$answer
    new_state <- process_answer_and_prepare_next(rv$cat_state, input$answer)
    rv$cat_state <- new_state
    showNotification("✓ Cavab qeydə alındı", type = "message", duration = 2)
  })
  
  observeEvent(input$next_question, {
    req(rv$cat_state)
    
    if (!rv$cat_state$answer_submitted) {
      showNotification("❌ Əvvəlcə cavabınızı təsdiq edin!", type = "error")
      return()
    }
    
    if (rv$cat_state$finished) {
      rv$screen <- "results"
      return()
    }
    
    if (!is.null(rv$cat_state$next_item)) {
      rv$cat_state$current_item <- rv$cat_state$next_item
      rv$cat_state$next_item <- NULL
      rv$cat_state$answer_submitted <- FALSE
      rv$current_answer <- NULL
      rv$screen <- "test"
    } else {
      rv$cat_state$finished <- TRUE
      rv$screen <- "results"
    }
  })
  
  render_results <- function() {
    req(rv$cat_state)
    
    results <- calculate_results(rv$cat_state$session_id)
    session_info <- get_session_info(rv$cat_state$session_id)
    responses <- get_session_responses(rv$cat_state$session_id)
    
    start_time <- as.POSIXct(session_info$start_time)
    end_time <- as.POSIXct(session_info$end_time)
    duration <- as.numeric(difftime(end_time, start_time, units = "mins"))
    
    tags$div(
      class = "main-box",
      div(class = "results-header",
          tags$h2("📊 TEST NƏTİCƏLƏRİ"),
          div(class = "performance-badge",
              style = paste0("background:", if(is.null(results)) "#6c757d" else results$performance_color),
              if(is.null(results)) "Heç bir cavab verilməyib" else results$performance_level)),
      
      div(class = "student-info",
          tags$p(paste0("👤 ", rv$student_name, " | 🏫 ", rv$school, " | ", rv$grade))),
      
      if(!is.null(results)) {
        div(class = "results-grid",
            div(class = "result-card", style = "background: linear-gradient(135deg, #00a65a, #008d4c);",
                tags$h3("✅ DOĞRU"), div(class = "big-number", results$correct_items)),
            div(class = "result-card", style = "background: linear-gradient(135deg, #dd4b39, #c23321);",
                tags$h3("❌ SƏHV"), div(class = "big-number", results$total_items - results$correct_items)),
            div(class = "result-card", style = "background: linear-gradient(135deg, #f39c12, #e67e22);",
                tags$h3("📊 FAİZ"), div(class = "big-number", paste0(results$accuracy, "%"))),
            div(class = "result-card", style = "background: linear-gradient(135deg, #3498db, #2980b9);",
                tags$h3("⏱️ VAXT"), div(class = "big-number", paste0(round(duration, 1), " dəq"))))
      },
      
      if(!is.null(results)) {
        div(class = "results-grid", style = "grid-template-columns: repeat(3, 1fr); margin-top: 12px;",
            div(class = "result-card", style = "background: linear-gradient(135deg, #667eea, #764ba2);",
                tags$h3("θ"), div(class = "big-number", results$theta)),
            div(class = "result-card", style = "background: linear-gradient(135deg, #9b59b6, #8e44ad);",
                tags$h3("SE"), div(class = "big-number", results$se)),
            div(class = "result-card", style = "background: linear-gradient(135deg, #e74c3c, #c0392b);",
                tags$h3("Scaled Score"), div(class = "big-number", results$scaled_score_200)))
      },
      
      if(!is.null(results) && nrow(responses) > 0) {
        tagList(
          tags$hr(style = "margin: 25px 0; border: none; border-top: 2px solid #e2e8f0;"),
          div(class = "section-title", "📈 Qabiliyyət Proqressi"),
          div(class = "table-container", DTOutput("progression_table")),
          div(class = "section-title", "📊 Vizual Analiz"),
          fluidRow(
            column(6, div(class = "chart-container", plotlyOutput("theta_chart", height = "350px"))),
            column(6, div(class = "chart-container", plotlyOutput("difficulty_chart", height = "350px")))
          ),
          div(class = "section-title", "📋 Detallı Cavab Analizi"),
          div(class = "table-container", DTOutput("detailed_responses"))
        )
      },
      
      br(),
      div(style = "background:linear-gradient(135deg, #28a745, #20c997); color:white; padding:20px; border-radius:12px; text-align:center;",
          tags$h2("✅ TƏŞƏKKÜRLƏR!", style = "margin:0 0 10px 0; font-size:1.7em;"),
          tags$h4(if(is.null(results)) "Vaxt bitdi və heç bir cavab verilmədi." else "Nəticələriniz uğurla qeyd edildi.", style = "margin:0 0 8px 0;"),
          tags$p("Proqramı bağlaya bilərsiniz.", style = "margin:0; font-size:17px;"))
    )
  }
  
  output$progression_table <- renderDT({
    req(rv$cat_state)
    responses <- get_session_responses(rv$cat_state$session_id)
    
    if (nrow(responses) == 0) {
      return(datatable(data.frame(Mesaj = "Məlumat yoxdur"), options = list(dom = 't'), rownames = FALSE))
    }
    
    progression_data <- data.frame(
      `Sual №` = 1:nrow(responses),
      `θ` = round(responses$theta_after, 3),
      `SE` = round(responses$se_after, 3),
      `95% Aralıq` = paste0("[", round(responses$theta_after - 1.96 * responses$se_after, 2), " ; ", round(responses$theta_after + 1.96 * responses$se_after, 2), "]"),
      `Cavab` = ifelse(responses$is_correct, "✓ Düzgün", "✗ Səhv"),
      check.names = FALSE
    )
    
    datatable(progression_data, options = list(pageLength = 15, dom = 'tip'), rownames = FALSE) %>%
      formatStyle('Cavab', backgroundColor = styleEqual(c("✓ Düzgün", "✗ Səhv"), c('#d4edda', '#f8d7da')))
  })
  
  output$theta_chart <- renderPlotly({
    req(rv$cat_state)
    responses <- get_session_responses(rv$cat_state$session_id)
    
    if (nrow(responses) == 0) {
      return(plot_ly() %>% layout(title = "Məlumat yoxdur", xaxis = list(visible = FALSE), yaxis = list(visible = FALSE)))
    }
    
    x_vals <- 1:nrow(responses)
    theta_vals <- responses$theta_after
    se_vals <- responses$se_after
    upper <- theta_vals + 1.96 * se_vals
    lower <- theta_vals - 1.96 * se_vals
    
    plot_ly() %>%
      add_trace(x = c(x_vals, rev(x_vals)), y = c(upper, rev(lower)), type = 'scatter', mode = 'none', fill = 'toself',
                fillcolor = 'rgba(102, 126, 234, 0.2)', line = list(width = 0), showlegend = TRUE, name = '95% İnterval', hoverinfo = 'skip') %>%
      add_trace(x = x_vals, y = theta_vals, type = 'scatter', mode = 'lines+markers', name = 'Qabiliyyət (θ)',
                line = list(color = '#667eea', width = 3), marker = list(size = 10, color = '#6366f1', line = list(color = 'white', width = 2))) %>%
      layout(title = "Qabiliyyət Səviyyəsi", xaxis = list(title = "Sual"), yaxis = list(title = "Theta"), plot_bgcolor = '#f8fafc')
  })
  
  output$difficulty_chart <- renderPlotly({
    req(rv$cat_state)
    results <- calculate_results(rv$cat_state$session_id)
    
    if (is.null(results) || nrow(results$difficulty_performance) == 0) {
      return(plot_ly() %>% layout(title = "Məlumat yoxdur", xaxis = list(visible = FALSE), yaxis = list(visible = FALSE)))
    }
    
    df <- results$difficulty_performance
    
    plot_ly(df, x = ~difficulty_level, y = ~correct, type = 'bar', name = 'Düzgün', marker = list(color = '#00a65a'),
            text = ~paste0(correct, "/", total, " (", percentage, "%)"), textposition = 'outside') %>%
      add_trace(y = ~(total - correct), name = 'Səhv', marker = list(color = '#dd4b39')) %>%
      layout(title = "Çətinlik üzrə Performans", xaxis = list(title = "Çətinlik"), yaxis = list(title = "Cavab Sayı"),
             barmode = 'stack', plot_bgcolor = '#f8fafc')
  })
  
  output$detailed_responses <- renderDT({
    req(rv$cat_state)
    responses <- get_session_responses(rv$cat_state$session_id)
    
    if (nrow(responses) == 0) {
      return(datatable(data.frame(Mesaj = "Məlumat yoxdur"), options = list(dom = 't'), rownames = FALSE))
    }
    
    detailed_data <- data.frame(
      `№` = 1:nrow(responses),
      `Çətinlik` = responses$difficulty_level,
      `b` = round(responses$difficulty, 2),
      `a` = round(responses$discrimination, 2),
      `Cavab` = responses$selected_answer,
      `Status` = ifelse(responses$is_correct, "✓", "✗"),
      `θ` = round(responses$theta_after, 3),
      `SE` = round(responses$se_after, 3),
      check.names = FALSE
    )
    
    datatable(detailed_data, options = list(pageLength = 15, dom = 'tip'), rownames = FALSE) %>%
      formatStyle('Status', backgroundColor = styleEqual(c("✓", "✗"), c('#d4edda', '#f8d7da')), fontWeight = 'bold', textAlign = 'center')
  })
}

shinyApp(ui = ui, server = server)

library(shiny)
library(httr)
library(jsonlite)

# ---------- FEN → Board ----------
fen_to_board <- function(fen) {
  
  fen_board <- strsplit(fen, " ")[[1]][1]
  rows <- strsplit(fen_board, "/")[[1]]
  
  board <- matrix("", nrow = 8, ncol = 8)
  
  for (r in 1:8) {
    row <- rows[r]
    c <- 1
    for (s in strsplit(row, "")[[1]]) {
      if (grepl("[1-8]", s)) {
        c <- c + as.integer(s)
      } else {
        board[9 - r, c] <- s
        c <- c + 1
      }
    }
  }
  board
}

# ---------- Unicode Figuren ----------
piece_unicode <- function(p) {
  switch(p,
         "K" = "\u2654", "Q" = "\u2655", "R" = "\u2656",
         "B" = "\u2657", "N" = "\u2658", "P" = "\u2659",
         "k" = "\u265A", "q" = "\u265B", "r" = "\u265C",
         "b" = "\u265D", "n" = "\u265E", "p" = "\u265F",
         ""
  )
}


# ------------ daily puzzle holen ----------------

# Funktion: Chess.com Daily Puzzle abrufen
get_daily_puzzle <- function() {
  url <- "https://api.chess.com/pub/puzzle"
  
  # API-Request
  res <- GET(url)
  
  # Überprüfung auf erfolgreichen Request
  if (status_code(res) != 200) {
    stop("Fehler beim Abrufen des Puzzles: HTTP ", status_code(res))
  }
  
  # JSON parsen
  data <- fromJSON(rawToChar(res$content))
  
  # Ergebnis ausgeben
  list(
    title = data$title,
    fen   = data$fen,
    pgn   = data$pgn,
    url   = data$url
  )
}

# Beispiel: Daily Puzzle abrufen
#puzzle <- get_daily_puzzle()
#print(puzzle$title)
#print(puzzle$fen)
#print(puzzle$pgn)
#print(puzzle$url)


ui <- fluidPage(
  
  puzzle <- get_daily_puzzle(),
  
  titlePanel("Interaktives Schachbrett"),
  textInput(
    "fen",
    "Startstellung (FEN):",
    #value = "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1" #Startaufstellung
    value = puzzle$fen                                                  #Schachpuzzle von Chess.com 
  ),
  plotOutput(
    "chessboard",
    width = "800px",
    height = "800px",
    click = "board_click"
  )
)

server <- function(input, output, session) {
  
  board <- reactiveVal(NULL)
  selected <- reactiveVal(NULL)
  
  # Initialisieren & FEN-Änderungen verarbeiten
  observeEvent(input$fen, {
    board(fen_to_board(input$fen))
    selected(NULL)
  }, ignoreInit = FALSE)
  
  observeEvent(input$board_click, {
    
    req(board())
    
    x <- floor(input$board_click$x)
    y <- floor(input$board_click$y)
    
    if (x < 1 || x > 8 || y < 1 || y > 8) return()
    
    sel <- selected()
    b <- board()
    
    if (is.null(sel)) {
      if (b[y, x] != "") {
        selected(c(x, y))
      }
    } else {
      b[y, x] <- b[sel[2], sel[1]]
      b[sel[2], sel[1]] <- ""
      
      board(b)
      selected(NULL)
    }
  })
  
  output$chessboard <- renderPlot({
    
    req(board())
    
    plot(
      NA,
      xlim = c(0, 9),
      ylim = c(0, 9),
      asp = 1,
      axes = FALSE
    )
    
    # Brett
    for (x in 1:8) {
      for (y in 1:8) {
        col <- ifelse((x + y) %% 2 == 0, "burlywood", "white")
        rect(x, y, x + 1, y + 1, col = col, border = "black")
      }
    }
    
    # Koordinaten
    for (i in 1:8) {
      text(i + 0.5, 0.5, letters[i], cex = 1.2)
      text(0.5, i + 0.5, i, cex = 1.2)
    }
    
    # Markierte Figur
    if (!is.null(selected())) {
      rect(
        selected()[1],
        selected()[2],
        selected()[1] + 1,
        selected()[2] + 1,
        border = "red",
        lwd = 5
      )
    }
    
    # Figuren
    b <- board()
    for (x in 1:8) {
      for (y in 1:8) {
        if (b[y, x] != "") {
          text(
            x + 0.5,
            y + 0.5,
            piece_unicode(b[y, x]),
            cex = 5
          )
        }
      }
    }
  })
}

shinyApp(ui, server)



library(shiny)
library(dplyr)

# -------------------------
# UTILIDADES
# -------------------------
valores <- c("2","3","4","5","6","7","8","9","T","J","Q","K","A")
palos <- c("♠","♥","♦","♣")

crear_mazo <- function() {
  expand.grid(valor = valores, palo = palos) |>
    mutate(id = paste0(valor, palo))
}

valor_numerico <- function(v) {
  match(v, valores)
}

# -------------------------
# CALCULO DE OUTS
# -------------------------
calcular_outs <- function(hand, board, mazo_restante) {

  todas <- rbind(hand, board)
  nums <- sort(unique(valor_numerico(todas$valor)))
  pals <- todas$palo

  outs_ids <- c()

  # -------------------------
  # COLOR (3 cartas)
  # -------------------------
  palo_counts <- table(pals)

  if (any(palo_counts == 3)) {
    palo_obj <- names(which.max(palo_counts))

    outs_color <- mazo_restante$id[
      mazo_restante$palo == palo_obj
    ]

    outs_ids <- c(outs_ids, outs_color)
  }

  # -------------------------
  # ESCALERA (faltan 2 cartas)
  # -------------------------
  outs_escalera_vals <- c()

  for (i in 1:10) {
    seq5 <- i:(i+4)
    faltantes <- setdiff(seq5, nums)

    if (length(faltantes) == 2) {
      outs_escalera_vals <- c(outs_escalera_vals, faltantes)
    }
  }

  outs_escalera_vals <- unique(outs_escalera_vals)

  outs_escalera_ids <- mazo_restante$id[
    valor_numerico(mazo_restante$valor) %in% outs_escalera_vals
  ]

  outs_ids <- c(outs_ids, outs_escalera_ids)

  # -------------------------
  # ANALISIS DE VALORES
  # -------------------------
  conteo <- table(valor_numerico(todas$valor))

  # -------------------------
  # TRIO (solo si hay pareja)
  # -------------------------
  if (any(conteo == 2)) {

    valores_pareja <- as.numeric(names(conteo[conteo == 2]))

    outs_trio <- mazo_restante$id[
      valor_numerico(mazo_restante$valor) %in% valores_pareja
    ]

    outs_ids <- c(outs_ids, outs_trio)
  }

  # -------------------------
  # FULL (desde doble pareja)
  # -------------------------
  if (sum(conteo == 2) >= 2) {

    valores_dobles <- as.numeric(names(conteo[conteo == 2]))

    outs_full <- mazo_restante$id[
      valor_numerico(mazo_restante$valor) %in% valores_dobles
    ]

    outs_ids <- c(outs_ids, outs_full)
  }

  # -------------------------
  # TRIO → FULL / POKER
  # -------------------------
  if (any(conteo == 3)) {

    valor_trio <- as.numeric(names(conteo[conteo == 3]))
    valores_sueltos <- as.numeric(names(conteo[conteo == 1]))

    outs_poker <- mazo_restante$id[
      valor_numerico(mazo_restante$valor) == valor_trio
    ]

    outs_full <- mazo_restante$id[
      valor_numerico(mazo_restante$valor) %in% valores_sueltos
    ]

    outs_ids <- c(outs_ids, outs_poker, outs_full)
  }

  # -------------------------
  # LIMPIEZA FINAL
  # -------------------------
  unique(outs_ids)
}

# -------------------------
# UI
# -------------------------
ui <- fluidPage(
  titlePanel("Entrenador Postflop Holdem"),
  uiOutput("main_view")
)

# -------------------------
# SERVER
# -------------------------
server <- function(input, output, session) {

  estado <- reactiveValues(
    mazo = NULL,
    hand = NULL,
    board = NULL,
    outs_ids = NULL,
    vista = "main"
  )

  nueva_ronda <- function() {

    mazo <- crear_mazo()
    mazo <- mazo[sample(nrow(mazo)),]

    hand <- mazo[1:2,]
    board <- mazo[3:5,]
    restante <- mazo[-(1:5),]

    estado$outs_ids <- calcular_outs(hand, board, restante)
    estado$mazo <- mazo
    estado$hand <- hand
    estado$board <- board
  }

  nueva_ronda()

  # -------------------------
  # UI DINÁMICA
  # -------------------------
  output$main_view <- renderUI({

    if (estado$vista == "main") {

      fluidPage(
        h3("Tu mano"),
        textOutput("hand"),

        h3("Flop"),
        textOutput("board"),

        numericInput("prob_input", "Tu probabilidad (%)", value = NA),

        actionButton("check", "Validar"),
        textOutput("resultado"),

        br(),
        actionButton("next_round", "Siguiente ronda"),
        actionButton("hint", "Ver pista")
      )

    } else {

      fluidPage(
        h3("Pista (mazo completo)"),
        h4(textOutput("outs_count")),
        tableOutput("hint_table"),
        actionButton("back", "Volver")
      )
    }
  })

  # -------------------------
  # OUTPUTS
  # -------------------------
  output$hand <- renderText({
    paste(estado$hand$id, collapse = " ")
  })

  output$board <- renderText({
    paste(estado$board$id, collapse = " ")
  })

  output$outs_count <- renderText({
    paste("Outs reales:", length(estado$outs_ids))
  })

  # -------------------------
  # VALIDACIÓN
  # -------------------------
  observeEvent(input$check, {

    req(input$prob_input)

    prob_real <- length(estado$outs_ids) * 4

    correcto <- abs(input$prob_input - prob_real) <= 2

    output$resultado <- renderText({
      if (correcto) "Correcto" else "Incorrecto"
    })
  })

  # -------------------------
  # NAVEGACIÓN
  # -------------------------
  observeEvent(input$next_round, {
    nueva_ronda()
    output$resultado <- renderText({""})
  })

  observeEvent(input$hint, {
    estado$vista <- "hint"
  })

  observeEvent(input$back, {
    estado$vista <- "main"
  })

  # -------------------------
  # PISTA
  # -------------------------
  output$hint_table <- renderTable({

    mazo <- estado$mazo
    outs_ids <- estado$outs_ids

    matriz <- matrix("", nrow = length(palos), ncol = length(valores))
    rownames(matriz) <- palos
    colnames(matriz) <- valores

    for (i in 1:nrow(mazo)) {

      carta <- mazo[i,]
      id <- carta$id

      if (id %in% estado$hand$id) {
        val <- paste0("[", id, "]")
      } else if (id %in% estado$board$id) {
        val <- paste0("(", id, ")")
      } else if (id %in% outs_ids) {
        val <- paste0("*", id, "*")
      } else {
        val <- id
      }

      matriz[carta$palo, carta$valor] <- val
    }

    as.data.frame(matriz, stringsAsFactors = FALSE)

  }, rownames = TRUE)

}

shinyApp(ui, server)
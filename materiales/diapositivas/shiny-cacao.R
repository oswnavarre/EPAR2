library(shiny)

# Datos simulados del libro.
cacao <- read.csv("cacao-regresion.csv")
modelo <- lm(rendimiento ~ fertilizacion, data = cacao)
limites <- range(cacao$fertilizacion)
curva <- data.frame(fertilizacion = seq(limites[1], limites[2], length.out = 100))
intervalos <- predict(modelo, curva, interval = "confidence")

ui <- fluidPage(
  titlePanel("Dosis de nitr\u00f3geno y rendimiento de cacao"),
  sidebarLayout(
    sidebarPanel(
      sliderInput(
        "dosis", "Dosis de nitr\u00f3geno (kg N/ha)",
        min = limites[1], max = limites[2], value = 120, step = 1
      ),
      textOutput("resultado"),
      helpText("Datos simulados. El intervalo corresponde a la media estimada.")
    ),
    mainPanel(plotOutput("grafico", height = "420px"))
  )
)

server <- function(input, output, session) {
  estimacion <- reactive({
    predict(modelo, data.frame(fertilizacion = input$dosis),
            interval = "confidence")[1, ]
  })

  output$resultado <- renderText({
    cifras <- format(round(estimacion(), 1), nsmall = 1, decimal.mark = ",", trim = TRUE)
    paste0("Rendimiento medio estimado: ", cifras[1], " kg/ha (IC del 95 %: ",
           cifras[2], " a ", cifras[3], " kg/ha).")
  })

  output$grafico <- renderPlot({
    plot(cacao$fertilizacion, cacao$rendimiento, type = "n",
         ylim = range(cacao$rendimiento, intervalos),
         xlab = "Dosis de nitr\u00f3geno (kg N/ha)",
         ylab = "Rendimiento de cacao (kg/ha)")
    polygon(c(curva$fertilizacion, rev(curva$fertilizacion)),
            c(intervalos[, "lwr"], rev(intervalos[, "upr"])),
            col = "#d5eae7", border = NA)
    points(cacao$fertilizacion, cacao$rendimiento, pch = 19, col = "#365b63")
    lines(curva$fertilizacion, intervalos[, "fit"], col = "#006572", lwd = 2)
    elegido <- estimacion()
    segments(input$dosis, elegido["lwr"], input$dosis, elegido["upr"],
             col = "#a14631", lwd = 2)
    points(input$dosis, elegido["fit"], pch = 19, col = "#a14631", cex = 1.5)
  })
}

shinyApp(ui, server)

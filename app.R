library(shiny)

alternativas_base <- function() {
  data.frame(
    Alternativa = c(
      "Alternativa A (Infraestructura Cloud)",
      "Alternativa B (Servidor On-Premise)",
      "Alternativa C (Arquitectura Híbrida)"
    ),
    Costo_USD = c(4500, 7200, 5600),
    Beneficio = c(86, 78, 92),
    Tiempo_Dias = c(15, 45, 25),
    Confiabilidad = c(88, 95, 91),
    stringsAsFactors = FALSE
  )
}

formatear_moneda <- function(x, digits = 0) {
  if (length(x) == 0 || is.na(x) || !is.finite(x)) return("N/A")
  signo <- ifelse(x < 0, "-", "")
  paste0(signo, "$", format(round(abs(x), digits), big.mark = ",", nsmall = digits, trim = TRUE))
}

acortar_texto <- function(txt, max_chars = 28) {
  vapply(txt, function(s) {
    if (is.na(s)) return("")
    if (nchar(s) <= max_chars) s else paste0(substr(s, 1, max_chars - 3), "...")
  }, character(1), USE.NAMES = FALSE)
}

normalizar_pesos <- function(w) {
  w[is.na(w) | w < 0] <- 0
  suma <- sum(w)
  if (suma <= 0) {
    return(rep(1 / length(w), length(w)))
  }
  w / suma
}

calcular_ranking_wsm <- function(df, w) {
  w <- normalizar_pesos(w)

  # Criterios de costo (minimización): min / x_i
  # Criterios de beneficio (maximización): x_i / max
  norm_costo <- min(df$Costo_USD) / pmax(df$Costo_USD, 1e-9)
  norm_benef <- df$Beneficio / max(c(df$Beneficio, 1e-9))
  norm_tiempo <- min(df$Tiempo_Dias) / pmax(df$Tiempo_Dias, 1e-9)
  norm_conf <- df$Confiabilidad / max(c(df$Confiabilidad, 1e-9))

  aportes <- cbind(
    Costo = 100 * w[1] * norm_costo,
    Beneficio = 100 * w[2] * norm_benef,
    Tiempo = 100 * w[3] * norm_tiempo,
    Confiabilidad = 100 * w[4] * norm_conf
  )

  puntaje <- rowSums(aportes)
  orden <- order(-puntaje, df$Costo_USD)

  df_out <- df[orden, , drop = FALSE]
  df_out$Puntaje_Total <- round(puntaje[orden], 2)
  df_out$Ranking <- seq_len(nrow(df_out))
  df_out <- df_out[, c("Ranking", "Alternativa", "Costo_USD", "Beneficio",
                       "Tiempo_Dias", "Confiabilidad", "Puntaje_Total")]
  rownames(df_out) <- NULL

  list(
    tabla = df_out,
    aportes = round(aportes[orden, , drop = FALSE], 2)
  )
}

simular_montecarlo <- function(precio, cv, cf, mu_d, sd_d, n_sim, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)

  mc_unit <- precio - cv
  pe_unidades <- if (mc_unit > 0) cf / mc_unit else Inf
  pe_ingresos <- if (is.finite(pe_unidades)) pe_unidades * precio else Inf

  demanda_sim <- pmax(0, stats::rnorm(n_sim, mean = mu_d, sd = sd_d))
  utilidad_sim <- mc_unit * demanda_sim - cf

  var_95 <- as.numeric(stats::quantile(utilidad_sim, 0.05))
  peor_5 <- utilidad_sim[utilidad_sim <= var_95]
  cvar_95 <- if (length(peor_5) > 0) mean(peor_5) else var_95
  margen_seguridad <- if (is.finite(pe_unidades) && mu_d > 0) {
    ((mu_d - pe_unidades) / mu_d) * 100
  } else {
    NA_real_
  }

  list(
    demanda = demanda_sim,
    utilidad = utilidad_sim,
    media_u = mean(utilidad_sim),
    mediana_u = stats::median(utilidad_sim),
    sd_u = stats::sd(utilidad_sim),
    prob_perdida = mean(utilidad_sim < 0) * 100,
    var_95 = var_95,
    cvar_95 = cvar_95,
    p95 = as.numeric(stats::quantile(utilidad_sim, 0.95)),
    pe_unidades = pe_unidades,
    pe_ingresos = pe_ingresos,
    margen_seguridad = margen_seguridad,
    mc_unit = mc_unit,
    precio = precio,
    cv = cv,
    cf = cf,
    mu_d = mu_d,
    n_sim = n_sim
  )
}

evaluar_prueba_hipotesis <- function(mu0, xbar, sd_val, n, alpha, tipo, metodo = "z") {
  se <- sd_val / sqrt(n)
  stat <- (xbar - mu0) / se
  gl <- n - 1
  simbolo <- if (metodo == "t") "t" else "z"

  if (metodo == "t") {
    if (tipo == "greater") {
      crit <- stats::qt(1 - alpha, df = gl)
      p_val <- 1 - stats::pt(stat, df = gl)
      rechaza <- stat >= crit
      crit_txt <- paste0(simbolo, " >= ", round(crit, 4))
    } else if (tipo == "less") {
      crit <- stats::qt(alpha, df = gl)
      p_val <- stats::pt(stat, df = gl)
      rechaza <- stat <= crit
      crit_txt <- paste0(simbolo, " <= ", round(crit, 4))
    } else {
      crit <- stats::qt(1 - alpha / 2, df = gl)
      p_val <- 2 * (1 - stats::pt(abs(stat), df = gl))
      rechaza <- abs(stat) >= crit
      crit_txt <- paste0("|", simbolo, "| >= ", round(crit, 4))
    }
    crit_ic <- stats::qt(1 - alpha / 2, df = gl)
  } else {
    if (tipo == "greater") {
      crit <- stats::qnorm(1 - alpha)
      p_val <- 1 - stats::pnorm(stat)
      rechaza <- stat >= crit
      crit_txt <- paste0(simbolo, " >= ", round(crit, 4))
    } else if (tipo == "less") {
      crit <- stats::qnorm(alpha)
      p_val <- stats::pnorm(stat)
      rechaza <- stat <= crit
      crit_txt <- paste0(simbolo, " <= ", round(crit, 4))
    } else {
      crit <- stats::qnorm(1 - alpha / 2)
      p_val <- 2 * (1 - stats::pnorm(abs(stat)))
      rechaza <- abs(stat) >= crit
      crit_txt <- paste0("|", simbolo, "| >= ", round(crit, 4))
    }
    crit_ic <- stats::qnorm(1 - alpha / 2)
  }

  list(
    stat = stat,
    crit = crit,
    p_val = p_val,
    rechaza = rechaza,
    crit_txt = crit_txt,
    se = se,
    gl = gl,
    ic_inf = xbar - crit_ic * se,
    ic_sup = xbar + crit_ic * se,
    cohen_d = (xbar - mu0) / sd_val,
    alpha = alpha,
    tipo = tipo,
    metodo = metodo,
    simbolo = simbolo
  )
}

evaluar_estado_global <- function(df_rank, mc_res, ht_res) {
  fin_ok <- mc_res$mc_unit > 0 && mc_res$prob_perdida < 10
  fin_mod <- mc_res$mc_unit > 0 && mc_res$prob_perdida <= 30

  if (fin_ok && ht_res$rechaza) {
    list(
      clase = "verdict-success",
      titulo = "DICTAMEN INTEGRAL: DECISIÓN ALTAMENTE RESPALDADA",
      detalle = paste0(
        "Los tres pilares analíticos convergen favorablemente: ",
        df_rank$Alternativa[1], " lidera la evaluación multicriterio (",
        df_rank$Puntaje_Total[1], "/100), el riesgo financiero es bajo (",
        round(mc_res$prob_perdida, 1), "% de pérdida) y la prueba estadística confirma una mejora significativa."
      )
    )
  } else if (mc_res$mc_unit <= 0 || mc_res$prob_perdida > 30) {
    list(
      clase = "verdict-danger",
      titulo = "DICTAMEN INTEGRAL: NO RECOMENDADO EN CONDICIONES ACTUALES",
      detalle = paste0(
        "Aunque ", df_rank$Alternativa[1], " encabeza el ranking multicriterio, el modelo de Monte Carlo ",
        "advierte una exposición financiera crítica (probabilidad de pérdida del ",
        round(mc_res$prob_perdida, 1), "%). Ajuste estructura de costos, precios o demanda antes de ejecutar."
      )
    )
  } else {
    list(
      clase = "verdict-warning",
      titulo = "DICTAMEN INTEGRAL: VIABLE CON RESERVAS / VALIDACIÓN ADICIONAL",
      detalle = paste0(
        "La alternativa líder (", df_rank$Alternativa[1], ") presenta viabilidad financiera ",
        ifelse(fin_ok, "favorable", "moderada"),
        ", pero ",
        ifelse(!ht_res$rechaza,
               "la muestra piloto aún no arroja evidencia estadística suficiente para confirmar el cambio.",
               "el riesgo de pérdida requiere monitoreo de demanda.")
      )
    )
  }
}

ui <- fluidPage(

  tags$head(
    tags$style(HTML("
      body {
        background-color: #f4f6f9;
        font-family: 'Segoe UI', Arial, sans-serif;
        color: #2c3e50;
      }
      .header-banner {
        background: linear-gradient(135deg, #1b365d 0%, #2c5e8a 100%);
        color: #ffffff;
        padding: 20px 28px;
        border-radius: 8px;
        margin-top: 15px;
        margin-bottom: 20px;
        box-shadow: 0 4px 10px rgba(0,0,0,0.1);
      }
      .header-banner h2 {
        margin: 0 0 6px 0;
        font-weight: 700;
        font-size: 24px;
      }
      .header-banner p {
        margin: 0;
        opacity: 0.92;
        font-size: 14px;
      }
      .card-panel {
        background-color: #ffffff;
        border-radius: 8px;
        padding: 18px;
        margin-bottom: 18px;
        border: 1px solid #e1e6ed;
        box-shadow: 0 2px 6px rgba(0,0,0,0.04);
      }
      .kpi-box {
        background-color: #f8fafc;
        border-left: 4px solid #2c5e8a;
        padding: 12px 14px;
        border-radius: 6px;
        margin-bottom: 12px;
      }
      .kpi-title {
        font-size: 11px;
        text-transform: uppercase;
        color: #64748b;
        font-weight: 600;
        letter-spacing: 0.3px;
      }
      .kpi-value {
        font-size: 19px;
        font-weight: 700;
        color: #1e293b;
        margin-top: 2px;
      }
      .kpi-sub {
        font-size: 11px;
        color: #64748b;
        margin-top: 2px;
      }
      .verdict-box {
        padding: 15px 18px;
        border-radius: 6px;
        margin-top: 10px;
        font-size: 14px;
        line-height: 1.55;
      }
      .verdict-success {
        background-color: #ecfdf5;
        border-left: 5px solid #10b981;
        color: #065f46;
      }
      .verdict-warning {
        background-color: #fffbeb;
        border-left: 5px solid #f59e0b;
        color: #92400e;
      }
      .verdict-danger {
        background-color: #fef2f2;
        border-left: 5px solid #ef4444;
        color: #991b1b;
      }
      .exec-card {
        background-color: #f8fafc;
        border: 1px solid #e2e8f0;
        border-radius: 6px;
        padding: 14px 16px;
        margin-bottom: 12px;
      }
    "))
  ),

  div(
    class = "header-banner",
    h2("SAD-R | Sistema de Apoyo a la Toma de Decisiones"),
    p("Plataforma analítica interactiva: Evaluación Multicriterio, Simulación Monte Carlo y Validación Estadística")
  ),

  tabsetPanel(
    id = "tabs_principales",
    type = "pills",

    
    # PESTAÑA 1: EVALUACIÓN MULTICRITERIO
    tabPanel(
      title = "1. Evaluación Multicriterio",
      br(),
      sidebarLayout(
        sidebarPanel(
          class = "card-panel",
          h4("Ponderación de Criterios"),
          p("Ajuste la importancia relativa de cada criterio (normalización automática al 100%):"),
          sliderInput("w_costo", "Costo de Inversión (Minimizar):", min = 0, max = 100, value = 30),
          sliderInput("w_beneficio", "Beneficio Esperado (Maximizar):", min = 0, max = 100, value = 35),
          sliderInput("w_tiempo", "Tiempo de Ejecución (Minimizar):", min = 0, max = 100, value = 15),
          sliderInput("w_conf", "Confiabilidad Técnica (Maximizar):", min = 0, max = 100, value = 20),
          uiOutput("pesos_normalizados_ui"),
          br(),
          fluidRow(
            column(6, actionButton("btn_pesos_igual", "Pesos Iguales", class = "btn-default btn-sm btn-block")),
            column(6, actionButton("btn_pesos_reset", "Pesos Base", class = "btn-default btn-sm btn-block"))
          ),
          hr(),
          h4("Gestión de Alternativas"),
          textInput("alt_nombre", "Nombre de la alternativa:", placeholder = "Ej. Alternativa D (Outsourcing)"),
          numericInput("alt_costo", "Costo estimado (USD):", value = 5000, min = 1, step = 100),
          numericInput("alt_beneficio", "Beneficio esperado (1 a 100):", value = 85, min = 1, max = 100),
          numericInput("alt_tiempo", "Tiempo de implementación (días):", value = 20, min = 1, max = 365),
          numericInput("alt_conf", "Nivel de confiabilidad (1 a 100):", value = 90, min = 1, max = 100),
          actionButton("btn_agregar", "Agregar Alternativa", class = "btn-primary btn-block"),
          br(),
          selectInput("alt_a_eliminar", "Seleccionar alternativa a quitar:", choices = NULL),
          fluidRow(
            column(6, actionButton("btn_eliminar", "Quitar Seleccionada", class = "btn-warning btn-sm btn-block")),
            column(6, actionButton("btn_restaurar_alts", "Restaurar Base", class = "btn-default btn-sm btn-block"))
          )
        ),
        mainPanel(
          div(
            class = "card-panel",
            h4("Ranking y Puntaje Ponderado de Alternativas"),
            tableOutput("tabla_multicriterio"),
            uiOutput("veredicto_multicriterio")
          ),
          div(
            class = "card-panel",
            fluidRow(
              column(7, h4("Comparación Gráfica de Desempeño Global")),
              column(5, div(style = "text-align:right; margin-top:6px;",
                            checkboxInput("mc_desglose", "Mostrar desglose por criterio", value = TRUE)))
            ),
            plotOutput("grafico_multicriterio", height = "340px")
          )
        )
      )
    ),

    
    # PESTAÑA 2: SIMULACIÓN DE RIESGO Y PUNTO DE EQUILIBRIO (MONTE CARLO)
    tabPanel(
      title = "2. Riesgo y Punto de Equilibrio",
      br(),
      sidebarLayout(
        sidebarPanel(
          class = "card-panel",
          h4("Parámetros Económicos y de Demanda"),
          numericInput("mc_precio", "Precio unitario de venta ($):", value = 50, min = 0.01, step = 1),
          numericInput("mc_cv", "Costo variable unitario ($):", value = 28, min = 0, step = 1),
          numericInput("mc_cf", "Costos fijos totales ($):", value = 12000, min = 0, step = 500),
          hr(),
          numericInput("mc_demanda_media", "Demanda promedio esperada (unidades):", value = 700, min = 1, step = 10),
          numericInput("mc_demanda_sd", "Desviación estándar de demanda:", value = 150, min = 0.1, step = 5),
          selectInput(
            "mc_n", "Número de escenarios simulados:",
            choices = c("1,000 escenarios" = 1000,
                        "5,000 escenarios" = 5000,
                        "10,000 escenarios" = 10000),
            selected = 5000
          ),
          checkboxInput("mc_semilla_fija", "Mantener semilla reproducible", value = TRUE),
          actionButton("btn_simular", "Recalcular Simulación", class = "btn-primary btn-block")
        ),
        mainPanel(
          div(
            class = "card-panel",
            h4("Indicadores Clave de Viabilidad Financiera"),
            uiOutput("kpis_montecarlo"),
            uiOutput("veredicto_montecarlo")
          ),
          div(
            class = "card-panel",
            h4("Distribución de Utilidades Simuladas (Monte Carlo)"),
            plotOutput("grafico_montecarlo", height = "320px")
          ),
          div(
            class = "card-panel",
            h4("Análisis Costo - Volumen - Utilidad (Punto de Equilibrio)"),
            plotOutput("grafico_equilibrio", height = "270px")
          )
        )
      )
    ),

    # PESTAÑA 3: VALIDACIÓN ESTADÍSTICA (PRUEBA DE HIPÓTESIS Z / t)
    tabPanel(
      title = "3. Validación Estadística",
      br(),
      sidebarLayout(
        sidebarPanel(
          class = "card-panel",
          h4("Contraste de Hipótesis de Una Muestra"),
          p("Evalúe si los datos de una prueba piloto justifican adoptar una decisión:"),
          radioButtons(
            "ht_metodo", "Distribución de referencia:",
            choices = c("Prueba Z (desviación poblacional conocida)" = "z",
                        "Prueba t de Student (desviación muestral s)" = "t"),
            selected = "z"
          ),
          numericInput("ht_mu0", "Valor estándar de referencia (H0):", value = 80, step = 0.5),
          numericInput("ht_xbar", "Media observada en muestra piloto:", value = 83.8, step = 0.5),
          numericInput("ht_sd", "Desviación estándar (sigma / s):", value = 11.5, min = 0.01, step = 0.5),
          numericInput("ht_n", "Tamaño de la muestra (n):", value = 36, min = 2, step = 1),
          selectInput(
            "ht_tipo", "Hipótesis Alternativa (H1):",
            choices = c("Mejora / Superior al estándar (Cola derecha: >)" = "greater",
                        "Reducción / Inferior al estándar (Cola izquierda: <)" = "less",
                        "Diferente al estándar (Bilateral: !=)" = "two.sided")
          ),
          selectInput(
            "ht_alpha", "Nivel de significancia (alpha):",
            choices = c("1% (alpha = 0.01 - Muy estricto)" = 0.01,
                        "5% (alpha = 0.05 - Estándar)" = 0.05,
                        "10% (alpha = 0.10 - Exploratorio)" = 0.10),
            selected = 0.05
          )
        ),
        mainPanel(
          div(
            class = "card-panel",
            h4("Indicadores y Resultado del Contraste"),
            uiOutput("kpis_hipotesis"),
            uiOutput("veredicto_hipotesis")
          ),
          div(
            class = "card-panel",
            h4("Distribución Teórica y Región Crítica"),
            plotOutput("grafico_hipotesis", height = "340px")
          )
        )
      )
    ),

    # PESTAÑA 4: REPORTE EJECUTIVO CONSOLIDADO Y EXPORTACIÓN
    tabPanel(
      title = "4. Informe Ejecutivo",
      br(),
      div(
        class = "card-panel",
        h3("Síntesis Integral para la Toma de Decisiones"),
        p("Este tablero consolida automáticamente los hallazgos cuantitativos de los tres módulos analíticos:"),
        uiOutput("veredicto_global_ui"),
        hr(),
        uiOutput("resumen_ejecutivo_global"),
        hr(),
        fluidRow(
          column(6, downloadButton("descargar_csv", "Descargar Matriz Multicriterio (.CSV)", class = "btn-success btn-block")),
          column(6, downloadButton("descargar_txt", "Descargar Informe Ejecutivo Completo (.TXT)", class = "btn-primary btn-block"))
        )
      )
    )
  )
)

#LÓGICA DEL SERVIDOR (SERVER)
server <- function(input, output, session) {

  # --- ESTADO REACTIVO INICIAL PARA EL MÓDULO 1 ---
  valores <- reactiveValues(
    alternativas = alternativas_base()
  )

  # Mantener actualizado el selector de alternativa a eliminar
  observe({
    updateSelectInput(
      session, "alt_a_eliminar",
      choices = valores$alternativas$Alternativa,
      selected = utils::tail(valores$alternativas$Alternativa, 1)
    )
  })

  # Botones rápidos de pesos
  observeEvent(input$btn_pesos_igual, {
    updateSliderInput(session, "w_costo", value = 25)
    updateSliderInput(session, "w_beneficio", value = 25)
    updateSliderInput(session, "w_tiempo", value = 25)
    updateSliderInput(session, "w_conf", value = 25)
  })

  observeEvent(input$btn_pesos_reset, {
    updateSliderInput(session, "w_costo", value = 30)
    updateSliderInput(session, "w_beneficio", value = 35)
    updateSliderInput(session, "w_tiempo", value = 15)
    updateSliderInput(session, "w_conf", value = 20)
  })

  # Agregar nueva alternativa con validación y retroalimentación al usuario
  observeEvent(input$btn_agregar, {
    nombre <- trimws(input$alt_nombre)
    if (!nzchar(nombre)) {
      showNotification("Ingrese un nombre válido para la alternativa.", type = "warning")
      return()
    }
    if (tolower(nombre) %in% tolower(valores$alternativas$Alternativa)) {
      showNotification("Ya existe una alternativa con ese nombre.", type = "warning")
      return()
    }
    if (any(is.na(c(input$alt_costo, input$alt_beneficio, input$alt_tiempo, input$alt_conf))) ||
        input$alt_costo <= 0 || input$alt_tiempo <= 0 ||
        input$alt_beneficio <= 0 || input$alt_conf <= 0) {
      showNotification("Todos los valores numéricos deben ser mayores que cero.", type = "error")
      return()
    }

    nueva_fila <- data.frame(
      Alternativa = nombre,
      Costo_USD = input$alt_costo,
      Beneficio = min(max(input$alt_beneficio, 1), 100),
      Tiempo_Dias = input$alt_tiempo,
      Confiabilidad = min(max(input$alt_conf, 1), 100),
      stringsAsFactors = FALSE
    )
    valores$alternativas <- rbind(valores$alternativas, nueva_fila)
    updateTextInput(session, "alt_nombre", value = "")
    showNotification(paste0("Alternativa '", nombre, "' agregada al análisis."), type = "message")
  })

  # Eliminar alternativa seleccionada (manteniendo mínimo 2)
  observeEvent(input$btn_eliminar, {
    if (nrow(valores$alternativas) <= 2) {
      showNotification("Debe mantener al menos 2 alternativas para poder comparar.", type = "warning")
      return()
    }
    idx <- which(valores$alternativas$Alternativa == input$alt_a_eliminar)
    if (length(idx) == 1) {
      eliminada <- valores$alternativas$Alternativa[idx]
      valores$alternativas <- valores$alternativas[-idx, , drop = FALSE]
      showNotification(paste0("Se eliminó '", eliminada, "'."), type = "message")
    }
  })

  observeEvent(input$btn_restaurar_alts, {
    valores$alternativas <- alternativas_base()
    showNotification("Se restauraron las alternativas base.", type = "message")
  })

  pesos_norm <- reactive({
    normalizar_pesos(c(input$w_costo, input$w_beneficio, input$w_tiempo, input$w_conf))
  })

  output$pesos_normalizados_ui <- renderUI({
    w <- round(pesos_norm() * 100, 1)
    HTML(paste0(
      "<div style='font-size:12px; color:#475569; background:#f1f5f9; padding:8px; border-radius:4px;'>",
      "<strong>Pesos efectivos:</strong> Costo ", w[1], "% | Beneficio ", w[2],
      "% | Tiempo ", w[3], "% | Confiabilidad ", w[4], "%</div>"
    ))
  })

  ranking_res <- reactive({
    calcular_ranking_wsm(valores$alternativas, pesos_norm())
  })

  ranking_df <- reactive({
    ranking_res()$tabla
  })

  output$tabla_multicriterio <- renderTable({
    df <- ranking_df()
    df$Costo_USD <- formatear_moneda(df$Costo_USD)
    df
  }, striped = TRUE, hover = TRUE, bordered = TRUE, width = "100%")

  output$veredicto_multicriterio <- renderUI({
    df <- ranking_df()
    ganadora <- df$Alternativa[1]
    pts_1 <- df$Puntaje_Total[1]
    pts_2 <- df$Puntaje_Total[2]
    ventaja <- round(pts_1 - pts_2, 2)

    detalle_ventaja <- if (ventaja == 0) {
      paste0("Empate técnico en el primer lugar con ", df$Alternativa[2], ".")
    } else {
      paste0("supera por <strong>+", ventaja, " puntos</strong> a la segunda opción (", df$Alternativa[2], ").")
    }

    HTML(paste0(
      "<div class='verdict-box verdict-success'>",
      "<strong>Decisión Recomendada:</strong> Seleccionar <strong>", ganadora, "</strong> ",
      "con un índice global de <strong>", pts_1, " / 100 puntos</strong> (", detalle_ventaja, ")",
      "</div>"
    ))
  })

  output$grafico_multicriterio <- renderPlot({
    res <- ranking_res()
    df <- res$tabla
    idx_inv <- nrow(df):1
    df_plot <- df[idx_inv, , drop = FALSE]
    etiquetas <- acortar_texto(df_plot$Alternativa, 30)

    par(mar = c(4.5, 14.5, 3, 2))

    if (isTRUE(input$mc_desglose)) {
      aportes_plot <- t(res$aportes[idx_inv, , drop = FALSE])
      col_criterios <- c("#3b82f6", "#10b981", "#f59e0b", "#6366f1")

      bp <- barplot(
        aportes_plot,
        names.arg = etiquetas,
        horiz = TRUE,
        las = 1,
        col = col_criterios,
        border = "#ffffff",
        xlim = c(0, 125),
        xlab = "Puntaje Ponderado Normalizado (0 - 100)",
        main = "Descomposición del Puntaje por Criterio",
        cex.names = 0.9
      )
      legend(
        "bottomright",
        legend = c("Costo", "Beneficio", "Tiempo", "Confiabilidad"),
        fill = col_criterios,
        border = NA,
        bty = "n",
        cex = 0.85
      )
    } else {
      colores <- ifelse(df_plot$Ranking == 1, "#10b981", "#2c5e8a")
      bp <- barplot(
        df_plot$Puntaje_Total,
        names.arg = etiquetas,
        horiz = TRUE,
        las = 1,
        col = colores,
        border = NA,
        xlim = c(0, 125),
        xlab = "Puntaje Ponderado Normalizado (0 - 100)",
        main = "Ranking de Alternativas Evaluadas",
        cex.names = 0.9
      )
    }

    grid(nx = NULL, ny = NA, col = "#e2e8f0", lty = "dotted")
    text(
      x = df_plot$Puntaje_Total + 1.8,
      y = bp,
      labels = paste0(df_plot$Puntaje_Total, " pts"),
      pos = 4,
      font = 2,
      col = "#1e293b",
      cex = 0.92
    )
  })

  # --- LÓGICA DEL MÓDULO 2: SIMULACIÓN MONTE CARLO ---
  sim_resultados <- reactive({
    validate(
      need(!is.na(input$mc_precio) && input$mc_precio > 0, "El precio unitario debe ser mayor que cero."),
      need(!is.na(input$mc_cv) && input$mc_cv >= 0, "El costo variable unitario no puede ser negativo."),
      need(!is.na(input$mc_cf) && input$mc_cf >= 0, "Los costos fijos no pueden ser negativos."),
      need(!is.na(input$mc_demanda_media) && input$mc_demanda_media > 0, "La demanda promedio debe ser mayor que cero."),
      need(!is.na(input$mc_demanda_sd) && input$mc_demanda_sd > 0, "La desviación estándar de demanda debe ser mayor que cero.")
    )

    semilla <- if (isTRUE(input$mc_semilla_fija)) 100 + input$btn_simular else NULL

    simular_montecarlo(
      precio = input$mc_precio,
      cv = input$mc_cv,
      cf = input$mc_cf,
      mu_d = input$mc_demanda_media,
      sd_d = input$mc_demanda_sd,
      n_sim = as.numeric(input$mc_n),
      seed = semilla
    )
  })

  output$kpis_montecarlo <- renderUI({
    res <- sim_resultados()
    pe_txt <- if (is.finite(res$pe_unidades)) paste0(ceiling(res$pe_unidades), " und.") else "No alcanza"
    ms_txt <- if (!is.na(res$margen_seguridad)) paste0(round(res$margen_seguridad, 1), "%") else "N/A"

    fluidRow(
      column(3, div(class = "kpi-box",
                    div(class = "kpi-title", "Punto de Equilibrio"),
                    div(class = "kpi-value", pe_txt),
                    div(class = "kpi-sub", paste("Margen seg.:", ms_txt)))),
      column(3, div(class = "kpi-box",
                    div(class = "kpi-title", "Utilidad Esperada"),
                    div(class = "kpi-value", formatear_moneda(res$media_u)),
                    div(class = "kpi-sub", paste("Mediana:", formatear_moneda(res$mediana_u))))),
      column(3, div(class = "kpi-box",
                    div(class = "kpi-title", "Prob. de Pérdida"),
                    div(class = "kpi-value", paste0(round(res$prob_perdida, 1), "%")),
                    div(class = "kpi-sub", paste("Escenarios:", format(res$n_sim, big.mark = ","))))),
      column(3, div(class = "kpi-box",
                    div(class = "kpi-title", "VaR 95% / CVaR 95%"),
                    div(class = "kpi-value", formatear_moneda(res$var_95)),
                    div(class = "kpi-sub", paste("Prom. peor 5%:", formatear_moneda(res$cvar_95)))))
    )
  })

  output$veredicto_montecarlo <- renderUI({
    res <- sim_resultados()
    if (res$mc_unit <= 0) {
      clase <- "verdict-danger"
      titulo <- "NO VIABLE (Margen de Contribución Negativo o Nulo):"
      detalle <- "El precio de venta no cubre el costo variable unitario. Se requiere reestructurar precios o costos."
    } else if (res$prob_perdida < 10) {
      clase <- "verdict-success"
      titulo <- "DECISIÓN VIABLE (Riesgo Bajo):"
      detalle <- paste0("La probabilidad de pérdida es apenas del ", round(res$prob_perdida, 1),
                        "%, con una utilidad promedio esperada de ", formatear_moneda(res$media_u, 2), ".")
    } else if (res$prob_perdida <= 30) {
      clase <- "verdict-warning"
      titulo <- "VIABLE CON CAUTELA (Riesgo Moderado):"
      detalle <- paste0("Existe un ", round(res$prob_perdida, 1),
                        "% de probabilidad de operar por debajo del punto de equilibrio. Considere cobertura o reducción de costos fijos.")
    } else {
      clase <- "verdict-danger"
      titulo <- "NO RECOMENDADO (Riesgo Alto):"
      detalle <- paste0("La probabilidad de pérdida asciende al ", round(res$prob_perdida, 1),
                        "%. El proyecto presenta alta exposición financiera bajo la volatilidad actual de demanda.")
    }

    HTML(paste0("<div class='verdict-box ", clase, "'><strong>", titulo, "</strong> ", detalle, "</div>"))
  })

  output$grafico_montecarlo <- renderPlot({
    res <- sim_resultados()
    u <- res$utilidad
    par(mar = c(4.5, 4.5, 2.8, 1.5))

    # Proteger hist() si el margen de contribución es 0 (varianza nula)
    if (diff(range(u)) < 1e-9) {
      val <- u[1]
      plot(
        c(val - 1, val + 1), c(0, res$n_sim), type = "n",
        main = "Distribución Degenerada (Margen Unitario = $0)",
        xlab = "Utilidad Neta ($)", ylab = "Frecuencia de Escenarios"
      )
      abline(v = val, col = "#dc2626", lwd = 4)
      text(val, res$n_sim * 0.5, paste("Utilidad constante =", formatear_moneda(val)), pos = 4, font = 2)
      return()
    }

    h <- hist(u, breaks = 35, plot = FALSE)
    colores_barras <- ifelse(h$mids < 0, "#fca5a5", "#93c5fd")

    plot(
      h, col = colores_barras, border = "#ffffff",
      main = "Histograma de Utilidades Simuladas (Zona Roja = Pérdida)",
      xlab = "Utilidad Neta ($)", ylab = "Frecuencia de Escenarios"
    )
    abline(v = 0, col = "#dc2626", lwd = 2.5, lty = 2)
    abline(v = res$media_u, col = "#1d4ed8", lwd = 2.5, lty = 1)
    abline(v = res$var_95, col = "#b45309", lwd = 2, lty = 3)
    legend(
      "topright",
      legend = c(
        "Equilibrio ($0)",
        paste0("Utilidad Media (", formatear_moneda(res$media_u), ")"),
        paste0("VaR 95% (", formatear_moneda(res$var_95), ")")
      ),
      col = c("#dc2626", "#1d4ed8", "#b45309"),
      lwd = c(2.5, 2.5, 2), lty = c(2, 1, 3), bty = "n", cex = 0.9
    )
  })

  output$grafico_equilibrio <- renderPlot({
    res <- sim_resultados()
    q_max <- max(res$mu_d * 1.6, ifelse(is.finite(res$pe_unidades), res$pe_unidades * 1.5, 100), 10)
    q_seq <- seq(0, q_max, length.out = 200)
    ingreso <- res$precio * q_seq
    costo_tot <- res$cf + res$cv * q_seq

    par(mar = c(4.5, 4.8, 2.8, 1.5))
    plot(
      q_seq, ingreso, type = "l", lwd = 2.5, col = "#10b981",
      ylim = c(0, max(ingreso, costo_tot) * 1.05),
      main = "Curvas de Ingreso Total vs. Costo Total",
      xlab = "Volumen de Demanda (unidades)", ylab = "Monto ($)"
    )
    lines(q_seq, costo_tot, lwd = 2.5, col = "#ef4444")
    abline(v = res$mu_d, col = "#64748b", lty = 3, lwd = 1.8)

    if (is.finite(res$pe_unidades) && res$pe_unidades <= q_max) {
      points(res$pe_unidades, res$pe_ingresos, pch = 19, col = "#1e293b", cex = 1.3)
      text(
        res$pe_unidades, res$pe_ingresos,
        labels = paste0(" Q* = ", ceiling(res$pe_unidades), " und."),
        pos = 4, font = 2, cex = 0.88, col = "#1e293b"
      )
    }

    legend(
      "topleft",
      legend = c("Ingreso Total", "Costo Total", paste0("Demanda Esperada (", round(res$mu_d), " und.)")),
      col = c("#10b981", "#ef4444", "#64748b"),
      lwd = c(2.5, 2.5, 1.8), lty = c(1, 1, 3), bty = "n", cex = 0.88
    )
  })

  # --- LÓGICA DEL MÓDULO 3: VALIDACIÓN ESTADÍSTICA (PRUEBA Z / t) ---
  hipotesis_res <- reactive({
    validate(
      need(!is.na(input$ht_mu0), "Ingrese un valor estándar de referencia (H0)."),
      need(!is.na(input$ht_xbar), "Ingrese la media observada en la muestra."),
      need(!is.na(input$ht_sd) && input$ht_sd > 0, "La desviación estándar debe ser mayor que cero."),
      need(!is.na(input$ht_n) && input$ht_n >= 2, "El tamaño de la muestra (n) debe ser al menos 2.")
    )

    evaluar_prueba_hipotesis(
      mu0 = input$ht_mu0,
      xbar = input$ht_xbar,
      sd_val = input$ht_sd,
      n = round(input$ht_n),
      alpha = as.numeric(input$ht_alpha),
      tipo = input$ht_tipo,
      metodo = input$ht_metodo
    )
  })

  output$kpis_hipotesis <- renderUI({
    r <- hipotesis_res()
    nivel_ic <- round((1 - r$alpha) * 100)

    fluidRow(
      column(3, div(class = "kpi-box",
                    div(class = "kpi-title", paste("Estadístico", r$simbolo)),
                    div(class = "kpi-value", round(r$stat, 4)),
                    div(class = "kpi-sub", paste("Error estándar:", round(r$se, 4))))),
      column(3, div(class = "kpi-box",
                    div(class = "kpi-title", "Valor p"),
                    div(class = "kpi-value", format.pval(r$p_val, digits = 4)),
                    div(class = "kpi-sub", paste("Nivel alpha =", r$alpha)))),
      column(3, div(class = "kpi-box",
                    div(class = "kpi-title", paste0("IC ", nivel_ic, "% (Bilateral)")),
                    div(class = "kpi-value", paste0("[", round(r$ic_inf, 2), ", ", round(r$ic_sup, 2), "]")),
                    div(class = "kpi-sub", paste("H0: mu =", input$ht_mu0)))),
      column(3, div(class = "kpi-box",
                    div(class = "kpi-title", "Tamaño del Efecto (d)"),
                    div(class = "kpi-value", round(r$cohen_d, 3)),
                    div(class = "kpi-sub", ifelse(r$metodo == "t", paste("gl =", r$gl), "Normal Estándar"))))
    )
  })

  output$veredicto_hipotesis <- renderUI({
    r <- hipotesis_res()
    clase <- if (r$rechaza) "verdict-success" else "verdict-warning"
    accion <- if (r$rechaza) {
      "SE RECHAZA H0: Existe evidencia estadística significativa para respaldar el cambio propuesto."
    } else {
      "NO SE RECHAZA H0: La evidencia muestral es insuficiente para justificar un cambio respecto al estándar actual."
    }

    HTML(paste0(
      "<div class='verdict-box ", clase, "'>",
      "<strong>", accion, "</strong><br>",
      "Estadístico de prueba: <strong>", r$simbolo, " = ", round(r$stat, 4), "</strong> | ",
      "Región crítica: <strong>", r$crit_txt, "</strong> | ",
      "Valor p: <strong>", format.pval(r$p_val, digits = 4), "</strong> (alpha = ", r$alpha, ")",
      "</div>"
    ))
  })

  output$grafico_hipotesis <- renderPlot({
    r <- hipotesis_res()
    lim_x <- min(max(4, ceiling(abs(r$stat)) + 1), 10)
    dens_fn <- if (r$metodo == "t") function(x) stats::dt(x, df = r$gl) else stats::dnorm
    titulo_dist <- if (r$metodo == "t") {
      paste0("Distribución t de Student (gl = ", r$gl, ") y Región de Rechazo")
    } else {
      "Distribución Normal Estándar N(0,1) y Región de Rechazo"
    }

    par(mar = c(4.5, 4.5, 2.8, 1.5))
    curve(
      dens_fn(x), from = -lim_x, to = lim_x, lwd = 2, col = "#1e293b",
      main = titulo_dist,
      xlab = paste("Valor", r$simbolo), ylab = "Densidad de Probabilidad"
    )

    # Sombrear región crítica
    if (r$tipo == "greater") {
      xs <- seq(r$crit, lim_x, length.out = 200)
      polygon(c(r$crit, xs, lim_x), c(0, dens_fn(xs), 0), col = rgb(0.94, 0.27, 0.27, 0.45), border = NA)
    } else if (r$tipo == "less") {
      xs <- seq(-lim_x, r$crit, length.out = 200)
      polygon(c(-lim_x, xs, r$crit), c(0, dens_fn(xs), 0), col = rgb(0.94, 0.27, 0.27, 0.45), border = NA)
    } else {
      xs1 <- seq(-lim_x, -r$crit, length.out = 150)
      xs2 <- seq(r$crit, lim_x, length.out = 150)
      polygon(c(-lim_x, xs1, -r$crit), c(0, dens_fn(xs1), 0), col = rgb(0.94, 0.27, 0.27, 0.45), border = NA)
      polygon(c(r$crit, xs2, lim_x), c(0, dens_fn(xs2), 0), col = rgb(0.94, 0.27, 0.27, 0.45), border = NA)
    }

    if (abs(r$stat) <= lim_x) {
      abline(v = r$stat, col = "#2563eb", lwd = 2.5, lty = 2)
    } else {
      borde <- sign(r$stat) * (lim_x - 0.3)
      abline(v = borde, col = "#2563eb", lwd = 2.5, lty = 2)
      text(borde, dens_fn(0) * 0.6, paste0(r$simbolo, " = ", round(r$stat, 2), " (fuera de escala)"),
           pos = ifelse(r$stat > 0, 2, 4), col = "#2563eb", font = 2, cex = 0.85)
    }

    legend(
      "topright",
      legend = c("Región Crítica (alpha)", paste0(r$simbolo, " observado = ", round(r$stat, 2))),
      fill = c(rgb(0.94, 0.27, 0.27, 0.45), NA),
      border = c(NA, NA),
      lty = c(NA, 2), lwd = c(NA, 2.5), col = c(NA, "#2563eb"), bty = "n"
    )
  })

  # --- LÓGICA DEL MÓDULO 4: RESUMEN EJECUTIVO Y EXPORTACIÓN ---
  output$veredicto_global_ui <- renderUI({
    g <- evaluar_estado_global(ranking_df(), sim_resultados(), hipotesis_res())
    HTML(paste0("<div class='verdict-box ", g$clase, "'><strong>", g$titulo, "</strong><br>", g$detalle, "</div>"))
  })

  output$resumen_ejecutivo_global <- renderUI({
    df <- ranking_df()
    mc <- sim_resultados()
    ht <- hipotesis_res()

    HTML(paste0(
      "<div class='exec-card'>",
      "<strong>1. Selección Estratégica (Multicriterio WSM):</strong><br>",
      "Alternativa líder: <strong>", df$Alternativa[1], "</strong> con un puntaje global de <strong>",
      df$Puntaje_Total[1], " / 100</strong> (Costo: ", formatear_moneda(df$Costo_USD[1]),
      ", Beneficio: ", df$Beneficio[1], ", Tiempo: ", df$Tiempo_Dias[1], " días, Confiabilidad: ",
      df$Confiabilidad[1], "%).</div>",

      "<div class='exec-card'>",
      "<strong>2. Factibilidad Financiera (Monte Carlo - ", format(mc$n_sim, big.mark = ","), " escenarios):</strong><br>",
      "Punto de equilibrio: <strong>", ifelse(is.finite(mc$pe_unidades), paste0(ceiling(mc$pe_unidades), " unidades"), "No alcanza"),
      "</strong> | Utilidad esperada: <strong>", formatear_moneda(mc$media_u, 2), "</strong> | ",
      "VaR 95%: <strong>", formatear_moneda(mc$var_95), "</strong> | ",
      "Probabilidad de pérdida: <strong>", round(mc$prob_perdida, 1), "%</strong>.</div>",

      "<div class='exec-card'>",
      "<strong>3. Respaldo Estadístico (Prueba ", toupper(ht$simbolo), "):</strong><br>",
      "Estadístico: <strong>", ht$simbolo, " = ", round(ht$stat, 4), "</strong> | ",
      "Valor p: <strong>", format.pval(ht$p_val, digits = 4), "</strong> (alpha = ", ht$alpha, ") | ",
      "Conclusión: <strong>",
      ifelse(ht$rechaza,
             "Sí existe evidencia estadística para aprobar el cambio propuesto.",
             "No existe evidencia estadística suficiente para modificar el estándar actual."),
      "</strong></div>"
    ))
  })

  output$descargar_csv <- downloadHandler(
    filename = function() {
      paste0("Reporte_Decision_SADR_", Sys.Date(), ".csv")
    },
    content = function(file) {
      res <- ranking_res()
      df_export <- cbind(res$tabla, round(res$aportes, 2))
      # Agregar BOM UTF-8 para compatibilidad directa con Excel en Windows
      con <- file(file, open = "wb")
      on.exit(close(con), add = TRUE)
      writeBin(charToRaw("\xEF\xBB\xBF"), con)
      utils::write.csv(df_export, con, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )

  output$descargar_txt <- downloadHandler(
    filename = function() {
      paste0("Informe_Ejecutivo_SADR_", Sys.Date(), ".txt")
    },
    content = function(file) {
      df <- ranking_df()
      mc <- sim_resultados()
      ht <- hipotesis_res()
      g <- evaluar_estado_global(df, mc, ht)

      lineas <- c(
        "======================================================================",
        "INFORME EJECUTIVO INTEGRADO - SAD-R",
        paste("Fecha de generación:", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
        "======================================================================",
        "",
        g$titulo,
        g$detalle,
        "",
        "1. EVALUACIÓN MULTICRITERIO (WSM NORMALIZADO)",
        paste("   - Mejor alternativa:", df$Alternativa[1], "| Puntaje:", df$Puntaje_Total[1], "/ 100"),
        paste("   - Segunda opción   :", df$Alternativa[2], "| Puntaje:", df$Puntaje_Total[2], "/ 100"),
        "",
        "2. SIMULACIÓN DE RIESGO Y PUNTO DE EQUILIBRIO (MONTE CARLO)",
        paste("   - Escenarios simulados :", format(mc$n_sim, big.mark = ",")),
        paste("   - Punto de equilibrio  :", ifelse(is.finite(mc$pe_unidades), paste(ceiling(mc$pe_unidades), "unidades"), "No alcanza")),
        paste("   - Utilidad esperada    :", formatear_moneda(mc$media_u, 2)),
        paste("   - VaR 95% / CVaR 95%   :", formatear_moneda(mc$var_95), "/", formatear_moneda(mc$cvar_95)),
        paste("   - Probabilidad pérdida :", paste0(round(mc$prob_perdida, 1), "%")),
        "",
        paste0("3. VALIDACIÓN ESTADÍSTICA (PRUEBA ", toupper(ht$simbolo), ")"),
        paste("   - Estadístico observado:", paste(ht$simbolo, "=", round(ht$stat, 4))),
        paste("   - Región crítica       :", ht$crit_txt),
        paste("   - Valor p              :", format.pval(ht$p_val, digits = 4), paste0("(alpha = ", ht$alpha, ")")),
        paste("   - Decisión             :", ifelse(ht$rechaza, "Se rechaza H0", "No se rechaza H0")),
        "======================================================================"
      )
      writeLines(lineas, con = file, useBytes = TRUE)
    }
  )
}
shinyApp(ui = ui, server = server)

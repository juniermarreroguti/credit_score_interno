# ==========================
# 0. PACOTES
# ==========================
if (!require("pacman")) install.packages("pacman")
pacman::p_load(shiny, bslib, highcharter, dplyr, tidyr, tibble)

# ==========================
# 1. BASE SINTÉTICA DE CRÉDITO
# ==========================
set.seed(2026)
n_cli <- 2500

# Score latente de risco (maior = menor risco)
risco_latente <- rnorm(n_cli, mean = 0, sd = 1)

# Sinais internos de relacionamento (0 a 100)
tempo_casa_meses <- pmax(1, round(rlnorm(n_cli, log(24), 0.6)))
freq_compras_6m  <- pmax(0, rpois(n_cli, lambda = pmax(1, 6 + 2.2 * risco_latente + rnorm(n_cli, 0, 1.5))))
ticket_medio     <- pmax(50, round(180 + 45 * risco_latente + rnorm(n_cli, 0, 55), 0))
atraso_interno_d <- pmax(0, round(rnorm(n_cli, mean = 6 - 4.5 * risco_latente, sd = 6)))
uso_app_pct      <- pmin(100, pmax(0, round(50 + 18 * risco_latente + rnorm(n_cli, 0, 16), 1)))

# Probabilidade real de default (PD) e evento observado (1 = inadimplente, 0 = adimplente)
lp_default <- -1.85 - 0.95 * risco_latente + 0.03 * atraso_interno_d - 0.015 * tempo_casa_meses
pd_real <- plogis(lp_default)
default_flag <- rbinom(n_cli, 1, pd_real)

# Score tradicional de bureau (300 a 900) — com ruído e cegueira parcial ao relacionamento
score_bureau <- pmin(900, pmax(300, round(
  610 + 75 * (0.55 * risco_latente + 0.45 * rnorm(n_cli, 0, 1)), 0
)))

dados_credito <- tibble(
  cliente_id = sprintf("CL-%05d", seq_len(n_cli)),
  tempo_casa_meses,
  freq_compras_6m,
  ticket_medio,
  atraso_interno_d,
  uso_app_pct,
  score_bureau,
  default_flag
)

# Ajuste de modelo interno (logístico) apenas com sinais de relacionamento
modelo_interno <- glm(
  default_flag ~ log1p(tempo_casa_meses) + freq_compras_6m + log1p(ticket_medio) +
    atraso_interno_d + uso_app_pct,
  data = dados_credito,
  family = binomial()
)

pd_interno <- as.numeric(predict(modelo_interno, type = "response"))

# Converte PD interno para escala 300-900 (quanto maior, melhor)
score_interno_raw <- round(900 - (pd_interno * 600), 0)
score_interno_raw <- pmin(900, pmax(300, score_interno_raw))

dados_credito <- dados_credito %>%
  mutate(
    pd_interno = pd_interno,
    score_interno = score_interno_raw
  )

# Funções auxiliares de avaliação (ROC / AUC / KS)
calcular_curva_roc <- function(y, score_bom) {
  cortes <- quantile(score_bom, probs = seq(0, 1, length.out = 51), na.rm = TRUE)
  cortes <- sort(unique(as.numeric(cortes)))
  n_pos <- sum(y == 0) # bons
  n_neg <- sum(y == 1) # maus

  rows <- lapply(cortes, function(c) {
    pred_bom <- score_bom >= c
    tpr <- sum(pred_bom & y == 0) / max(1, n_pos)
    fpr <- sum(pred_bom & y == 1) / max(1, n_neg)
    tibble(corte = c, tpr = tpr, fpr = fpr, ks = abs(tpr - fpr))
  })
  df <- bind_rows(rows) %>% arrange(fpr, tpr)
  # Regra do trapézio para AUC aproximada
  auc <- sum(diff(df$fpr) * (head(df$tpr, -1) + tail(df$tpr, -1)) / 2)
  list(curva = df, auc = round(auc, 3), ks = round(max(df$ks), 3))
}

# ==========================
# 2. TEMA BSLIB - IDENTIDADE VISUAL PROFISSIONAL
# ==========================
tema_app <- bs_theme(
  version    = 5,
  bootswatch = "zephyr",
  bg         = "#f3f6fb",
  fg         = "#182538",
  primary    = "#2563eb",
  secondary  = "#64748b",
  success    = "#0f9f79",
  danger     = "#dc4c64",
  info       = "#0b83b6",
  base_font  = font_google("Inter"),
  heading_font = font_google("Inter")
) %>%
  bs_add_rules("
    :root {
      --app-navy: #101d35;
      --app-blue: #2563eb;
      --app-teal: #0f9f79;
      --app-muted: #718096;
      --app-border: #e5eaf2;
      --app-shadow: 0 8px 24px rgba(16, 29, 53, .06);
    }

    html, body { min-height: 100%; }
    body {
      background: linear-gradient(135deg, #f4f7fb 0%, #edf2f8 100%);
      color: #182538;
      font-family: 'Inter', sans-serif;
    }

    /* Barra superior */
    .navbar {
      background: linear-gradient(105deg, #101d35 0%, #172b4d 58%, #1e3a63 100%) !important;
      border: 0 !important;
      box-shadow: 0 5px 20px rgba(10, 25, 48, .18);
      min-height: 66px;
    }
    .navbar .navbar-brand, .navbar .nav-link, .navbar .navbar-toggler {
      color: #f8fafc !important;
    }
    .navbar .navbar-brand {
      font-weight: 750; letter-spacing: -.35px; font-size: 1.08rem;
    }
    .navbar .nav-link {
      opacity: .78; font-weight: 550; margin: 0 3px;
      border-radius: 8px; transition: all .2s ease;
    }
    .navbar .nav-link:hover, .navbar .nav-link.active {
      opacity: 1; background: rgba(255,255,255,.13) !important;
    }

    /* Fundo e espaçamento do conteúdo */
    .bslib-page-fill, .tab-content, .tab-pane { background: transparent; }
    .tab-content { padding-top: 18px; padding-bottom: 28px; }
    .container-fluid { max-width: 1800px; }

    /* Cabeçalho de apresentação */
    .credit-hero {
      position: relative; overflow: hidden;
      margin: 18px 0 8px; padding: 25px 30px;
      color: #fff; border-radius: 18px;
      background: linear-gradient(115deg, #14233e 0%, #1d3b66 62%, #2563a6 100%);
      box-shadow: 0 12px 28px rgba(20, 43, 77, .16);
    }
    .credit-hero:after {
      content: ''; position: absolute; width: 260px; height: 260px;
      right: -65px; top: -145px; border-radius: 50%;
      border: 35px solid rgba(255,255,255,.07);
    }
    .credit-hero h2 { margin: 0 0 7px; font-size: 1.45rem; font-weight: 750; letter-spacing: -.5px; }
    .credit-hero p { margin: 0; color: #d6e3f5; font-size: .92rem; }
    .synthetic-tag {
      display: inline-block; margin-top: 13px; padding: 5px 10px;
      border: 1px solid rgba(255,255,255,.25); border-radius: 30px;
      background: rgba(255,255,255,.10); color: #eaf2ff;
      font-size: .70rem; font-weight: 700; letter-spacing: .7px;
      text-transform: uppercase;
    }

    /* Cards */
    .card {
      border: 1px solid rgba(226,232,240,.9) !important;
      border-radius: 15px !important;
      background: rgba(255,255,255,.97) !important;
      box-shadow: var(--app-shadow) !important;
      overflow: hidden;
    }
    .card-header {
      background: #fff !important; border-bottom: 1px solid #edf1f6 !important;
      color: #26364d !important; padding: 15px 19px !important;
      font-weight: 700 !important; font-size: .91rem;
    }
    .card-body { padding: 19px !important; }

    /* Indicadores */
    .bslib-value-box {
      border: 0 !important; border-radius: 15px !important;
      box-shadow: var(--app-shadow) !important; min-height: 120px;
      overflow: hidden;
    }
    .bslib-value-box .value-box-title {
      font-size: .77rem !important; font-weight: 650 !important; opacity: .88;
    }
    .bslib-value-box .value-box-value {
      font-size: clamp(1.45rem, 2vw, 2rem) !important; font-weight: 760 !important;
      letter-spacing: -.6px;
    }

    /* Barra lateral */
    .sidebar {
      background: #fff !important; border-right: 1px solid #e5eaf2 !important;
      box-shadow: 5px 0 18px rgba(16,29,53,.035);
    }
    .sidebar h5 { color: #1e3556; font-weight: 750; letter-spacing: -.2px; }
    .sidebar label { color: #34445b; font-size: .82rem; font-weight: 650; }
    .sidebar .form-control, .sidebar .selectize-input {
      border: 1px solid #dce4ef; border-radius: 9px; box-shadow: none;
    }
    .sidebar hr { border-color: #e8edf4; opacity: 1; }

    /* Controles e botões */
    .btn-primary {
      border: 0 !important; border-radius: 9px !important;
      background: linear-gradient(100deg, #2563eb, #1d4ed8) !important;
      box-shadow: 0 5px 12px rgba(37,99,235,.20); font-weight: 650;
    }
    .btn-primary:hover { filter: brightness(1.06); transform: translateY(-1px); }
    .irs--shiny .irs-bar, .irs--shiny .irs-single, .irs--shiny .irs-from, .irs--shiny .irs-to {
      background: #2563eb; border-color: #2563eb;
    }
    .irs--shiny .irs-handle { border-color: #2563eb; }

    /* Tabelas e gráficos */
    table { color: #34445b !important; }
    .table thead th { color: #34445b; font-size: .78rem; text-transform: uppercase; letter-spacing: .35px; }
    .highcharts-background { fill: transparent; }
    .highcharts-title, .highcharts-subtitle { font-family: Inter, sans-serif !important; }

    @media (max-width: 768px) {
      .credit-hero { padding: 20px; margin-top: 10px; }
      .credit-hero h2 { font-size: 1.2rem; }
      .tab-content { padding-top: 10px; }
    }
    
    /* =====================================================
   CORREÇÃO DE CONTRASTE — CARDS DE INDICADORES
   ===================================================== */

.bslib-value-box {
  background: #FFFFFF !important;
  border: 1px solid #D8E0EA !important;
  border-radius: 16px !important;
  box-shadow: 0 4px 14px rgba(15, 23, 42, 0.08) !important;
}

/* Títulos dos indicadores */
.bslib-value-box .value-box-title {
  color: #475569 !important;
  font-size: 13px !important;
  font-weight: 600 !important;
  opacity: 1 !important;
}

/* Valores principais */
.bslib-value-box .value-box-value {
  color: #0F172A !important;
  font-size: 30px !important;
  font-weight: 800 !important;
  opacity: 1 !important;
}

/* Textos complementares */
.bslib-value-box p,
.bslib-value-box small,
.bslib-value-box span {
  opacity: 1 !important;
}

/* Evita que o conteúdo fique apagado */
.bslib-value-box * {
  text-shadow: none !important;
}
    
    
  ")

# ==========================
# 3. UI
# ==========================
ui <- page_navbar(
  title = "CREDIT INTELLIGENCE | Score Interno vs Bureau",
  theme = tema_app,
  fillable = TRUE,

  header = tags$div(
    class = "credit-hero",
    tags$h2("Credit Intelligence | Análise Comparativa de Score"),
    tags$p("Visão integrada de risco, relacionamento e potencial de decisão de crédito."),
    tags$span(class = "synthetic-tag", "Ambiente demonstrativo • Base 100% sintética")
  ),

  sidebar = sidebar(
    width = 300,
    bg = "#ffffff",

    tags$div(
      style = "padding: 4px 0 10px;",
      tags$span("PAINEL DE CONTROLE", style = "font-size: .68rem; letter-spacing: 1px; color: #7b8ba3; font-weight: 800;"),
      tags$p("Ajuste os parâmetros para explorar os cenários.", style = "margin: 5px 0 0; color: #64748b; font-size: .8rem;")
    ),

    sliderInput("corte_bureau", "Corte Mínimo Bureau", min = 400, max = 800, value = 620, step = 10),
    sliderInput("corte_interno", "Corte Mínimo Score Interno", min = 400, max = 800, value = 640, step = 10),
    sliderInput("peso_blend", "Peso do Score Interno (Híbrido)", min = 0, max = 1, value = 0.7, step = 0.05),

    hr(),
    p(
      "Protótipo com base sintética de relacionamento e regressão logística para demonstrar ganho marginal frente ao bureau tradicional.",
      style = "font-size: 0.78rem; line-height: 1.55; color: #64748b; background: #f3f6fb; padding: 11px; border-radius: 9px;"
    )
  ),

  # --- ABA 1: VISÃO EXECUTIVA ---
  nav_panel(
    title = "Visão Executiva",
    layout_column_wrap(
      width = 1/4,
      fill = FALSE,
      uiOutput("kpi_aprov_hibrido"),
      uiOutput("kpi_bad_bureau"),
      uiOutput("kpi_bad_hibrido"),
      uiOutput("kpi_ganho_ks")
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(
        full_screen = TRUE,
        card_header("Taxa de Inadimplência Observada por Decil de Score"),
        highchartOutput("chart_decis", height = "400px")
      ),
      card(
        full_screen = TRUE,
        card_header("Quadrantes: Bureau vs Score Interno"),
        highchartOutput("chart_quadrantes", height = "400px")
      )
    )
  ),

  # --- ABA 2: DISCRIMINAÇÃO (ROC / KS) ---
  nav_panel(
    title = "Poder de Discriminação",
    layout_columns(
      col_widths = c(8, 4),
      card(
        full_screen = TRUE,
        card_header("Curva ROC (Bons vs Maus)"),
        highchartOutput("chart_roc", height = "420px")
      ),
      card(
        card_header("Resumo Estatístico"),
        tableOutput("tabela_metricas"),
        hr(),
        p(
          "AUC e KS maiores indicam melhor separação entre clientes adimplentes e inadimplentes na base de relacionamento.",
          style = "font-size: 0.85rem; color: #64748b;"
        )
      )
    )
  ),

  # --- ABA 3: SIMULADOR INDIVIDUAL ---
  nav_panel(
    title = "Simulador de Cliente",
    layout_columns(
      col_widths = c(4, 8),
      card(
        card_header("Perfil do Cliente"),
        sliderInput("sim_bureau", "Score Bureau", min = 300, max = 900, value = 570, step = 10),
        sliderInput("sim_tempo", "Tempo de Casa (meses)", min = 1, max = 120, value = 36, step = 1),
        sliderInput("sim_freq", "Compras nos Últimos 6 Meses", min = 0, max = 25, value = 11, step = 1),
        sliderInput("sim_ticket", "Ticket Médio (R$)", min = 50, max = 800, value = 290, step = 10),
        sliderInput("sim_atraso", "Maior Atraso Interno (dias)", min = 0, max = 60, value = 1, step = 1),
        sliderInput("sim_app", "Engajamento no App / Canal (%)", min = 0, max = 100, value = 85, step = 5)
      ),
      card(
        card_header("Decisão Comparada"),
        layout_column_wrap(
          width = 1/3,
          fill = FALSE,
          uiOutput("sim_box_bureau"),
          uiOutput("sim_box_interno"),
          uiOutput("sim_box_hibrido")
        ),
        hr(),
        highchartOutput("chart_sim_comparacao", height = "270px")
      )
    )
  )
)

# ==========================
# 4. SERVER
# ==========================
server <- function(input, output, session) {

  base_avaliada <- reactive({
    w <- input$peso_blend
    dados_credito %>%
      mutate(
        score_hibrido = round(w * score_interno + (1 - w) * score_bureau, 0),
        aprov_bureau  = score_bureau >= input$corte_bureau,
        aprov_interno = score_interno >= input$corte_interno,
        aprov_hibrido = score_hibrido >= ((input$corte_bureau + input$corte_interno) / 2),
        quadrante = case_when(
          !aprov_bureau & aprov_interno ~ "Resgatados (Bureau baixo, Interno alto)",
          aprov_bureau & !aprov_interno ~ "Bloqueados (Bureau alto, Interno baixo)",
          aprov_bureau & aprov_interno  ~ "Aprovados em ambos",
          TRUE                          ~ "Reprovados em ambos"
        )
      )
  })

  roc_objs <- reactive({
    df <- base_avaliada()
    list(
      bureau  = calcular_curva_roc(df$default_flag, df$score_bureau),
      interno = calcular_curva_roc(df$default_flag, df$score_interno),
      hibrido = calcular_curva_roc(df$default_flag, df$score_hibrido)
    )
  })

  # --- KPIs ---
  output$kpi_aprov_hibrido <- renderUI({
    taxa <- mean(base_avaliada()$aprov_hibrido) * 100
    value_box(title = "Aprovação (Híbrido)", value = paste0(round(taxa, 1), "%"), theme = "primary")
  })

  output$kpi_bad_bureau <- renderUI({
    df <- base_avaliada() %>% filter(aprov_bureau)
    bad <- ifelse(nrow(df) > 0, mean(df$default_flag) * 100, 0)
    value_box(title = "Inadimplência (Só Bureau)", value = paste0(round(bad, 2), "%"), theme = "secondary")
  })

  output$kpi_bad_hibrido <- renderUI({
    df <- base_avaliada() %>% filter(aprov_hibrido)
    bad <- ifelse(nrow(df) > 0, mean(df$default_flag) * 100, 0)
    value_box(title = "Inadimplência (Híbrido)", value = paste0(round(bad, 2), "%"), theme = "success")
  })

  output$kpi_ganho_ks <- renderUI({
    r <- roc_objs()
    delta_ks <- (r$hibrido$ks - r$bureau$ks) * 100
    sinal <- ifelse(delta_ks >= 0, "+", "")
    value_box(
      title = "Ganho de KS vs Bureau",
      value = paste0(sinal, round(delta_ks, 1), " p.p."),
      theme = "info"
    )
  })

  # --- GRÁFICOS ABA 1 ---
  output$chart_decis <- renderHighchart({
    df <- base_avaliada()

    dec_bur <- df %>%
      mutate(decil = ntile(score_bureau, 10)) %>%
      group_by(decil) %>%
      summarise(bad_rate = round(mean(default_flag) * 100, 1), .groups = "drop")

    dec_int <- df %>%
      mutate(decil = ntile(score_interno, 10)) %>%
      group_by(decil) %>%
      summarise(bad_rate = round(mean(default_flag) * 100, 1), .groups = "drop")

    dec_hib <- df %>%
      mutate(decil = ntile(score_hibrido, 10)) %>%
      group_by(decil) %>%
      summarise(bad_rate = round(mean(default_flag) * 100, 1), .groups = "drop")

    highchart() %>%
      hc_chart(backgroundColor = "transparent", type = "line") %>%
      hc_xAxis(categories = paste0("D", 1:10), title = list(text = "Decil (D1 = Menor Score, D10 = Maior Score)")) %>%
      hc_yAxis(title = list(text = "Taxa de Inadimplência (%)"), gridLineColor = "#eef2f6") %>%
      hc_tooltip(shared = TRUE, valueSuffix = "%") %>%
      hc_add_series(name = "Bureau", data = as.numeric(dec_bur$bad_rate), color = "#94a3b8") %>%
      hc_add_series(name = "Score Interno", data = as.numeric(dec_int$bad_rate), color = "#16a34a") %>%
      hc_add_series(name = "Híbrido", data = as.numeric(dec_hib$bad_rate), color = "#2563eb", lineWidth = 3)
  })

  output$chart_quadrantes <- renderHighchart({
    res <- base_avaliada() %>%
      count(quadrante) %>%
      arrange(desc(n))

    highchart() %>%
      hc_chart(backgroundColor = "transparent", type = "bar") %>%
      hc_xAxis(categories = as.character(res$quadrante)) %>%
      hc_yAxis(title = list(text = "Clientes"), gridLineColor = "#eef2f6") %>%
      hc_plotOptions(bar = list(dataLabels = list(enabled = TRUE, format = "{point.y}"))) %>%
      hc_add_series(name = "Clientes", data = as.numeric(res$n), color = "#0284c7")
  })

  # --- GRÁFICOS ABA 2 ---
  output$chart_roc <- renderHighchart({
    r <- roc_objs()

    pts_bur <- lapply(seq_len(nrow(r$bureau$curva)), function(i) {
      list(round(r$bureau$curva$fpr[i], 3), round(r$bureau$curva$tpr[i], 3))
    })
    pts_int <- lapply(seq_len(nrow(r$interno$curva)), function(i) {
      list(round(r$interno$curva$fpr[i], 3), round(r$interno$curva$tpr[i], 3))
    })
    pts_hib <- lapply(seq_len(nrow(r$hibrido$curva)), function(i) {
      list(round(r$hibrido$curva$fpr[i], 3), round(r$hibrido$curva$tpr[i], 3))
    })

    highchart() %>%
      hc_chart(backgroundColor = "transparent", type = "line") %>%
      hc_xAxis(title = list(text = "Taxa de Falsos Positivos (FPR)"), min = 0, max = 1, gridLineColor = "#eef2f6") %>%
      hc_yAxis(title = list(text = "Taxa de Verdadeiros Positivos (TPR)"), min = 0, max = 1, gridLineColor = "#eef2f6") %>%
      hc_tooltip(shared = FALSE, valueDecimals = 3) %>%
      hc_add_series(name = "Aleatório", data = list(list(0, 0), list(1, 1)), dashStyle = "Dash", color = "#cbd5e1") %>%
      hc_add_series(name = paste0("Bureau (AUC ", r$bureau$auc, ")"), data = pts_bur, color = "#94a3b8") %>%
      hc_add_series(name = paste0("Interno (AUC ", r$interno$auc, ")"), data = pts_int, color = "#16a34a") %>%
      hc_add_series(name = paste0("Híbrido (AUC ", r$hibrido$auc, ")"), data = pts_hib, color = "#2563eb", lineWidth = 3)
  })

  output$tabela_metricas <- renderTable({
    r <- roc_objs()
    tibble(
      Modelo = c("Bureau", "Score Interno", "Híbrido"),
      AUC    = c(r$bureau$auc, r$interno$auc, r$hibrido$auc),
      KS     = c(r$bureau$ks, r$interno$ks, r$hibrido$ks)
    )
  }, width = "100%", striped = TRUE, hover = TRUE)

  # --- SIMULADOR ABA 3 ---
  simulacao <- reactive({
    novo <- tibble(
      tempo_casa_meses = input$sim_tempo,
      freq_compras_6m  = input$sim_freq,
      ticket_medio     = input$sim_ticket,
      atraso_interno_d = input$sim_atraso,
      uso_app_pct      = input$sim_app
    )
    pd_int <- as.numeric(predict(modelo_interno, newdata = novo, type = "response"))
    sc_int <- pmin(900, pmax(300, round(900 - pd_int * 600, 0)))
    sc_bur <- input$sim_bureau
    sc_hib <- round(input$peso_blend * sc_int + (1 - input$peso_blend) * sc_bur, 0)

    list(
      bureau = sc_bur,
      interno = sc_int,
      hibrido = sc_hib,
      aprov_bur = sc_bur >= input$corte_bureau,
      aprov_int = sc_int >= input$corte_interno,
      aprov_hib = sc_hib >= ((input$corte_bureau + input$corte_interno) / 2)
    )
  })

  output$sim_box_bureau <- renderUI({
    s <- simulacao()
    value_box(
      title = paste("Bureau:", s$bureau),
      value = ifelse(s$aprov_bur, "Aprovado", "Negado"),
      theme = ifelse(s$aprov_bur, "secondary", "danger")
    )
  })

  output$sim_box_interno <- renderUI({
    s <- simulacao()
    value_box(
      title = paste("Interno:", s$interno),
      value = ifelse(s$aprov_int, "Aprovado", "Negado"),
      theme = ifelse(s$aprov_int, "success", "danger")
    )
  })

  output$sim_box_hibrido <- renderUI({
    s <- simulacao()
    value_box(
      title = paste("Híbrido:", s$hibrido),
      value = ifelse(s$aprov_hib, "Aprovado", "Negado"),
      theme = ifelse(s$aprov_hib, "primary", "danger")
    )
  })

  output$chart_sim_comparacao <- renderHighchart({
    s <- simulacao()
    highchart() %>%
      hc_chart(backgroundColor = "transparent", type = "bar") %>%
      hc_xAxis(categories = c("Bureau", "Score Interno", "Híbrido")) %>%
      hc_yAxis(title = list(text = "Score (300-900)"), min = 300, max = 900, gridLineColor = "#eef2f6") %>%
      hc_plotOptions(bar = list(dataLabels = list(enabled = TRUE, format = "{point.y}"))) %>%
      hc_add_series(name = "Score", data = as.numeric(c(s$bureau, s$interno, s$hibrido)), color = "#2563eb")
  })
}

shinyApp(ui, server)
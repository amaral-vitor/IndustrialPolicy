# ============================================================
# APP SHINY - Política Industrial em Modelo de Equilíbrio Geral
# Dois setores: Tradicional (T) e Moderno/Industrial (M)
# Comparação: sem política x com política industrial
# Equações em LaTeX com MathJax usando raw strings do R
# ============================================================

# ------------------------------------------------------------
# 1. Pacotes
# ------------------------------------------------------------
pacotes <- c(
  "shiny",
  "shinydashboard",
  "dplyr",
  "tidyr",
  "ggplot2",
  "plotly",
  "scales",
  "DT"
)

instalar <- pacotes[!pacotes %in% installed.packages()[, "Package"]]
if (length(instalar) > 0) install.packages(instalar)

library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)
library(scales)
library(DT)

# ------------------------------------------------------------
# 2. Funções do modelo
# ------------------------------------------------------------

producao_tradicional <- function(A_T, L_T) {
  A_T * L_T
}

producao_moderna <- function(A_M, K, H, L_M, alpha, beta) {
  expo_L <- 1 - alpha - beta
  A_M * (K^alpha) * (H^beta) * (L_M^expo_L)
}

mpk_moderna <- function(A_M, K, H, L_M, alpha, beta) {
  expo_L <- 1 - alpha - beta
  alpha * A_M * (K^(alpha - 1)) * (H^beta) * (L_M^expo_L)
}

capital_otimo <- function(A_M, H, L_M, alpha, beta, r, tau_K) {
  expo_L <- 1 - alpha - beta
  custo_capital <- (1 - tau_K) * r
  if (custo_capital <= 0) custo_capital <- 1e-6
  ((alpha * A_M * (H^beta) * (L_M^expo_L)) / custo_capital)^(1 / (1 - alpha))
}

simular_modelo <- function(
    T_periodos = 30,
    L_total = 100,
    A_T0 = 1.00,
    A_M0 = 1.20,
    K0 = 80,
    H0 = 80,
    alpha = 0.35,
    beta = 0.30,
    r = 0.08,
    delta_K = 0.05,
    delta_H = 0.03,
    phi = 0.010,
    psi = 0.000,
    theta = 0.55,
    s_R = 0.30,
    s_P = 0.08,
    eta = 0.05,
    G_E = 2.0,
    tau_K = 0.20,
    sens_LM = 25,
    share_M_base = 0.30,
    custo_distorcao = 0.02
) {
  
  # Evita expoente negativo ou nulo para o trabalho no setor moderno
  if (alpha + beta >= 0.95) {
    beta <- 0.95 - alpha
  }
  
  sigma <- s_R * theta + s_P * (1 - theta)
  
  rodar_cenario <- function(com_politica = FALSE) {
    
    tau_efetivo <- ifelse(com_politica, tau_K, 0)
    nome_cenario <- ifelse(com_politica, "Com política industrial", "Sem política industrial")
    
    base <- tibble(
      t = 0:T_periodos,
      A_T = NA_real_,
      A_M = NA_real_,
      K = NA_real_,
      H = NA_real_,
      L_M = NA_real_,
      L_T = NA_real_,
      Y_T = NA_real_,
      Y_M = NA_real_,
      Y = NA_real_,
      MPK = NA_real_,
      Investimento = NA_real_,
      Poupanca = NA_real_,
      Educacao = NA_real_,
      Custo_Fiscal = NA_real_,
      Custo_Distorcao = NA_real_,
      Bem_Estar_Liquido = NA_real_,
      cenario = nome_cenario
    )
    
    base$A_T[1] <- A_T0
    base$A_M[1] <- A_M0
    base$K[1] <- K0
    base$H[1] <- H0
    
    for (i in seq_len(nrow(base))) {
      
      L_M_pre <- max(1, min(L_total - 1, share_M_base * L_total))
      
      K_desejado <- capital_otimo(
        A_M = base$A_M[i],
        H = base$H[i],
        L_M = L_M_pre,
        alpha = alpha,
        beta = beta,
        r = r,
        tau_K = tau_efetivo
      )
      
      # Regra reduzida para a alocação de trabalho no setor moderno.
      # A política aumenta a atratividade relativa do setor moderno.
      atratividade_M <- log(1 + K_desejado / max(base$K[i], 1)) + tau_efetivo
      share_M <- share_M_base + (sens_LM / 100) * atratividade_M
      share_M <- max(0.05, min(0.95, share_M))
      
      base$L_M[i] <- share_M * L_total
      base$L_T[i] <- L_total - base$L_M[i]
      
      base$Y_T[i] <- producao_tradicional(base$A_T[i], base$L_T[i])
      base$Y_M[i] <- producao_moderna(base$A_M[i], base$K[i], base$H[i], base$L_M[i], alpha, beta)
      base$Y[i] <- base$Y_T[i] + base$Y_M[i]
      
      base$MPK[i] <- mpk_moderna(base$A_M[i], base$K[i], base$H[i], base$L_M[i], alpha, beta)
      base$Poupanca[i] <- sigma * base$Y[i]
      base$Investimento[i] <- base$Poupanca[i]
      base$Educacao[i] <- eta * (1 - theta) * base$Y[i] + G_E
      base$Custo_Fiscal[i] <- tau_efetivo * r * base$K[i]
      base$Custo_Distorcao[i] <- custo_distorcao * tau_efetivo * base$Y[i]
      base$Bem_Estar_Liquido[i] <- base$Y[i] - base$Custo_Fiscal[i] - base$Custo_Distorcao[i]
      
      if (i < nrow(base)) {
        base$K[i + 1] <- (1 - delta_K) * base$K[i] + base$Investimento[i]
        base$H[i + 1] <- (1 - delta_H) * base$H[i] + base$Educacao[i]
        
        # Learning by doing no setor moderno
        base$A_M[i + 1] <- base$A_M[i] * (1 + phi * base$L_M[i] / L_total)
        
        # Spillover opcional do setor moderno para o tradicional
        base$A_T[i + 1] <- base$A_T[i] * (1 + psi * base$L_M[i] / L_total)
      }
    }
    
    base
  }
  
  bind_rows(
    rodar_cenario(FALSE),
    rodar_cenario(TRUE)
  )
}

# ------------------------------------------------------------
# 3. Interface
# ------------------------------------------------------------

ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(title = "Política Industrial"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Modelo", tabName = "modelo", icon = icon("chart-line")),
      menuItem("Comparação", tabName = "comparacao", icon = icon("balance-scale")),
      menuItem("Tabela", tabName = "tabela", icon = icon("table")),
      menuItem("Equações", tabName = "equacoes", icon = icon("square-root-alt"))
    ),
    
    hr(),
    
    sliderInput("T_periodos", "Períodos", min = 5, max = 80, value = 30, step = 1),
    
    h4("Tecnologia"),
    sliderInput("A_T0", "Produtividade inicial setor tradicional (A_T)", min = 0.3, max = 2.5, value = 1.0, step = 0.05),
    sliderInput("A_M0", "Produtividade inicial setor moderno (A_M)", min = 0.3, max = 3.0, value = 1.2, step = 0.05),
    sliderInput("alpha", "Peso do capital físico (alpha)", min = 0.05, max = 0.75, value = 0.35, step = 0.01),
    sliderInput("beta", "Peso do capital humano (beta)", min = 0.05, max = 0.75, value = 0.30, step = 0.01),
    
    h4("Estoques iniciais"),
    sliderInput("K0", "Capital físico inicial (K0)", min = 10, max = 300, value = 80, step = 5),
    sliderInput("H0", "Capital humano inicial (H0)", min = 10, max = 300, value = 80, step = 5),
    
    h4("Política industrial"),
    sliderInput("tau_K", "Subsídio ao custo do capital (tau_K)", min = 0, max = 0.80, value = 0.20, step = 0.01),
    sliderInput("phi", "Learning by doing no setor moderno (phi)", min = 0, max = 0.08, value = 0.010, step = 0.001),
    sliderInput("psi", "Spillover para setor tradicional (psi)", min = 0, max = 0.04, value = 0.000, step = 0.001),
    sliderInput("custo_distorcao", "Custo de distorção da política", min = 0, max = 0.20, value = 0.02, step = 0.005),
    
    h4("Agentes e distribuição"),
    sliderInput("theta", "Concentração de renda no agente rico (theta)", min = 0.10, max = 0.95, value = 0.55, step = 0.01),
    sliderInput("s_R", "Propensão a poupar do agente rico", min = 0, max = 0.80, value = 0.30, step = 0.01),
    sliderInput("s_P", "Propensão a poupar do agente pobre", min = 0, max = 0.80, value = 0.08, step = 0.01),
    sliderInput("eta", "Sensibilidade da educação à renda do pobre", min = 0, max = 0.30, value = 0.05, step = 0.005),
    sliderInput("G_E", "Gasto público em educação", min = 0, max = 30, value = 2, step = 0.5),
    
    h4("Mercado de trabalho"),
    sliderInput("L_total", "Trabalho total", min = 50, max = 300, value = 100, step = 10),
    sliderInput("share_M_base", "Parcela inicial no setor moderno", min = 0.05, max = 0.90, value = 0.30, step = 0.01),
    sliderInput("sens_LM", "Sensibilidade da alocação de trabalho à política", min = 0, max = 80, value = 25, step = 1),
    
    h4("Parâmetros macro"),
    sliderInput("r", "Custo do capital / juros (r)", min = 0.01, max = 0.30, value = 0.08, step = 0.005),
    sliderInput("delta_K", "Depreciação do capital físico", min = 0, max = 0.30, value = 0.05, step = 0.005),
    sliderInput("delta_H", "Depreciação do capital humano", min = 0, max = 0.30, value = 0.03, step = 0.005)
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side { background-color: #f7f9fb; }
        .box { border-radius: 8px; }
        .small-box { border-radius: 8px; }
        h3 { font-weight: 700; }
        .math-section p { font-size: 16px; }
      "))
    ),
    
    tabItems(
      
      # ========================================================
      # Aba 1: Modelo
      # ========================================================
      tabItem(
        tabName = "modelo",
        fluidRow(
          valueBoxOutput("box_Y_final", width = 3),
          valueBoxOutput("box_ganho", width = 3),
          valueBoxOutput("box_H_final", width = 3),
          valueBoxOutput("box_regra", width = 3)
        ),
        fluidRow(
          box(width = 6, title = "Produto agregado", status = "primary", solidHeader = TRUE,
              plotlyOutput("plot_Y", height = "350px")),
          box(width = 6, title = "Produto por setor", status = "primary", solidHeader = TRUE,
              plotlyOutput("plot_setores", height = "350px"))
        ),
        fluidRow(
          box(width = 6, title = "Capital físico e capital humano", status = "primary", solidHeader = TRUE,
              plotlyOutput("plot_KH", height = "350px")),
          box(width = 6, title = "Produtividade do setor moderno", status = "primary", solidHeader = TRUE,
              plotlyOutput("plot_AM", height = "350px"))
        )
      ),
      
      # ========================================================
      # Aba 2: Comparação
      # ========================================================
      tabItem(
        tabName = "comparacao",
        fluidRow(
          box(width = 6, title = "Diferença: com política - sem política", status = "warning", solidHeader = TRUE,
              plotlyOutput("plot_diferencas", height = "350px")),
          box(width = 6, title = "Alocação de trabalho", status = "warning", solidHeader = TRUE,
              plotlyOutput("plot_trabalho", height = "350px"))
        ),
        fluidRow(
          box(width = 6, title = "Custo fiscal e distorção", status = "warning", solidHeader = TRUE,
              plotlyOutput("plot_custos", height = "350px")),
          box(width = 6, title = "Regra de decisão", status = "warning", solidHeader = TRUE,
              uiOutput("texto_regra"))
        )
      ),
      
      # ========================================================
      # Aba 3: Tabela
      # ========================================================
      tabItem(
        tabName = "tabela",
        fluidRow(
          box(width = 12, title = "Resultados simulados", status = "primary", solidHeader = TRUE,
              DTOutput("tabela_resultados"))
        )
      ),
      
      # ========================================================
      # Aba 4: Equações em LaTeX
      # ========================================================
      tabItem(
        tabName = "equacoes",
        fluidRow(
          box(
            width = 12,
            title = "Equações do modelo",
            status = "primary",
            solidHeader = TRUE,
            div(
              class = "math-section",
              withMathJax(
                HTML(r"---(
                <h3>1. Estrutura da economia</h3>

                <p>A economia possui dois setores: tradicional \(T\) e moderno-industrial \(M\).</p>

                <p>A dotação total de trabalho é:</p>
                \[
                L = L_T + L_M
                \]

                <p>O setor tradicional possui tecnologia linear:</p>
                \[
                Y_T = A_T L_T
                \]

                <p>O setor moderno utiliza capital físico, capital humano e trabalho:</p>
                \[
                Y_M = A_M K^{\alpha} H^{\beta} L_M^{1-\alpha-\beta}
                \]

                <p>O produto agregado é:</p>
                \[
                Y = Y_T + Y_M
                \]

                <hr>

                <h3>2. Learning by doing</h3>

                <p>A produtividade do setor moderno evolui conforme:</p>
                \[
                A_{M,t+1} = A_{M,t}\left(1 + \phi \frac{L_{M,t}}{L}\right)
                \]

                <p>Em uma versão com spillover para o setor tradicional:</p>
                \[
                A_{T,t+1} = A_{T,t}\left(1 + \psi \frac{L_{M,t}}{L}\right)
                \]

                <p>Com:</p>
                \[
                \phi \geq 0, \quad \psi \geq 0
                \]

                <hr>

                <h3>3. Firma moderna sem política industrial</h3>

                <p>A firma moderna maximiza lucro:</p>
                \[
                \max_{K,L_M} \Pi_M =
                A_M K^{\alpha}H^{\beta}L_M^{1-\alpha-\beta}
                - rK - w_M L_M
                \]

                <p>A condição de primeira ordem para o capital é:</p>
                \[
                \alpha A_M K^{\alpha-1}H^{\beta}L_M^{1-\alpha-\beta} = r
                \]

                <p>Ou seja:</p>
                \[
                MPK = r
                \]

                <hr>

                <h3>4. Firma moderna com política industrial</h3>

                <p>Com subsídio ao custo do capital, a firma resolve:</p>
                \[
                \max_{K,L_M} \Pi_M =
                A_M K^{\alpha}H^{\beta}L_M^{1-\alpha-\beta}
                - (1-\tau_K)rK - w_M L_M
                \]

                <p>A condição de primeira ordem passa a ser:</p>
                \[
                \alpha A_M K^{\alpha-1}H^{\beta}L_M^{1-\alpha-\beta}
                =
                (1-\tau_K)r
                \]

                <p>Logo:</p>
                \[
                MPK = (1-\tau_K)r
                \]

                <p>Como \(0 < \tau_K < 1\), o subsídio reduz o custo privado do capital e induz maior investimento no setor moderno.</p>

                <hr>

                <h3>5. Capital ótimo no setor moderno</h3>

                <p>A demanda ótima por capital pode ser escrita como:</p>
                \[
                K^* =
                \left[
                \frac{
                \alpha A_M H^{\beta}L_M^{1-\alpha-\beta}
                }{
                (1-\tau_K)r
                }
                \right]^{\frac{1}{1-\alpha}}
                \]

                <p>Do modelo seguem:</p>
                \[
                \frac{\partial K^*}{\partial \tau_K} > 0
                \]

                \[
                \frac{\partial K^*}{\partial H} > 0
                \]

                \[
                \frac{\partial^2 K^*}{\partial \tau_K \partial H} > 0
                \]

                <p>Ou seja, política industrial e capital humano são complementares.</p>

                <hr>

                <h3>6. Dois agentes: rico e pobre</h3>

                <p>A renda agregada é distribuída entre dois agentes domésticos:</p>
                \[
                Y_t = Y_{R,t} + Y_{P,t}
                \]

                <p>O agente rico recebe:</p>
                \[
                Y_{R,t} = \theta Y_t
                \]

                <p>O agente pobre recebe:</p>
                \[
                Y_{P,t} = (1-\theta)Y_t
                \]

                <p>Quanto maior \(\theta\), maior a concentração de renda.</p>

                <hr>

                <h3>7. Poupança agregada</h3>

                <p>A poupança do agente rico é:</p>
                \[
                S_{R,t} = s_R Y_{R,t}
                \]

                <p>A poupança do agente pobre é:</p>
                \[
                S_{P,t} = s_P Y_{P,t}
                \]

                <p>A poupança agregada é:</p>
                \[
                S_t = S_{R,t} + S_{P,t}
                \]

                <p>Substituindo:</p>
                \[
                S_t = s_R \theta Y_t + s_P(1-\theta)Y_t
                \]

                \[
                S_t = \left[s_R\theta + s_P(1-\theta)\right]Y_t
                \]

                <p>Definindo:</p>
                \[
                \sigma(\theta) = s_R\theta + s_P(1-\theta)
                \]

                <p>Temos:</p>
                \[
                S_t = \sigma(\theta)Y_t
                \]

                <hr>

                <h3>8. Acumulação de capital físico</h3>

                <p>Em economia fechada:</p>
                \[
                I_t = S_t
                \]

                <p>Logo, o capital físico evolui segundo:</p>
                \[
                K_{t+1} = (1-\delta_K)K_t + I_t
                \]

                \[
                K_{t+1} = (1-\delta_K)K_t + \sigma(\theta)Y_t
                \]

                <hr>

                <h3>9. Acumulação de capital humano</h3>

                <p>O capital humano evolui conforme:</p>
                \[
                H_{t+1} = (1-\delta_H)H_t + E_t
                \]

                <p>O investimento em educação depende da renda do agente pobre e do gasto público em educação:</p>
                \[
                E_t = \eta Y_{P,t} + G_t^E
                \]

                <p>Como \(Y_{P,t}=(1-\theta)Y_t\), temos:</p>
                \[
                E_t = \eta(1-\theta)Y_t + G_t^E
                \]

                <p>Portanto:</p>
                \[
                \frac{\partial E_t}{\partial \theta} = -\eta Y_t < 0
                \]

                <p>Ou seja, maior desigualdade reduz o investimento privado em educação e diminui a acumulação futura de capital humano.</p>

                <hr>

                <h3>10. Restrição orçamentária do governo</h3>

                <p>O governo financia o subsídio ao capital e o gasto em educação por impostos:</p>
                \[
                G_t^E + \tau_K rK_t = \tau Y_t
                \]

                <hr>

                <h3>11. Regra de decisão da política industrial</h3>

                <p>A política industrial é desejável quando os ganhos produtivos e dinâmicos superam os custos fiscais e as distorções:</p>
                \[
                \Delta Y_M + \Delta A_{M,t+1} > C_F + C_D
                \]

                <p>Incluindo o custo de oportunidade do setor tradicional:</p>
                \[
                \Delta Y_M + \Delta Y_T + \Delta A_{M,t+1} > C_F + C_D
                \]

                <p>Com spillover para o setor tradicional:</p>
                \[
                \Delta Y_M + \Delta Y_T + \Delta A_{M,t+1} + \Delta A_{T,t+1}
                >
                C_F + C_D
                \]

                <p>De forma geral:</p>
                \[
                F(H,\sigma,\phi,1-\theta) > C_F + C_D
                \]

                <p>com:</p>
                \[
                \frac{\partial F}{\partial H}>0,
                \quad
                \frac{\partial F}{\partial \sigma}>0,
                \quad
                \frac{\partial F}{\partial \phi}>0,
                \quad
                \frac{\partial F}{\partial (1-\theta)}>0
                \]

                <p>Assim, a política industrial tende a funcionar melhor quando há capital humano elevado, poupança suficiente, baixa desigualdade e fortes externalidades de aprendizado.</p>
                )---")
              )
            )
          )
        )
      )
    )
  )
)

# ------------------------------------------------------------
# 4. Servidor
# ------------------------------------------------------------

server <- function(input, output, session) {
  
  dados <- reactive({
    validate(
      need(
        input$alpha + input$beta < 0.95,
        "A soma alpha + beta deve ser menor que 0,95 para manter expoente positivo do trabalho."
      )
    )
    
    simular_modelo(
      T_periodos = input$T_periodos,
      L_total = input$L_total,
      A_T0 = input$A_T0,
      A_M0 = input$A_M0,
      K0 = input$K0,
      H0 = input$H0,
      alpha = input$alpha,
      beta = input$beta,
      r = input$r,
      delta_K = input$delta_K,
      delta_H = input$delta_H,
      phi = input$phi,
      psi = input$psi,
      theta = input$theta,
      s_R = input$s_R,
      s_P = input$s_P,
      eta = input$eta,
      G_E = input$G_E,
      tau_K = input$tau_K,
      sens_LM = input$sens_LM,
      share_M_base = input$share_M_base,
      custo_distorcao = input$custo_distorcao
    )
  })
  
  diff_final <- reactive({
    df <- dados() %>% filter(t == max(t))
    sem <- df %>% filter(cenario == "Sem política industrial")
    com <- df %>% filter(cenario == "Com política industrial")
    
    tibble(
      ganho_Y = com$Y - sem$Y,
      ganho_W = com$Bem_Estar_Liquido - sem$Bem_Estar_Liquido,
      ganho_H = com$H - sem$H,
      ganho_AM = com$A_M - sem$A_M
    )
  })
  
  output$box_Y_final <- renderValueBox({
    df <- dados() %>% filter(t == max(t), cenario == "Com política industrial")
    valueBox(
      value = round(df$Y, 1),
      subtitle = "Produto final com política",
      icon = icon("industry"),
      color = "blue"
    )
  })
  
  output$box_ganho <- renderValueBox({
    d <- diff_final()
    cor <- ifelse(d$ganho_Y >= 0, "green", "red")
    valueBox(
      value = round(d$ganho_Y, 1),
      subtitle = "Ganho de produto vs. sem política",
      icon = icon("plus-circle"),
      color = cor
    )
  })
  
  output$box_H_final <- renderValueBox({
    d <- diff_final()
    cor <- ifelse(d$ganho_H >= 0, "green", "red")
    valueBox(
      value = round(d$ganho_H, 1),
      subtitle = "Diferença em capital humano",
      icon = icon("graduation-cap"),
      color = cor
    )
  })
  
  output$box_regra <- renderValueBox({
    d <- diff_final()
    recomendacao <- ifelse(d$ganho_W > 0, "Recomendável", "Não recomendável")
    cor <- ifelse(d$ganho_W > 0, "green", "red")
    valueBox(
      value = recomendacao,
      subtitle = "Regra pelo bem-estar líquido",
      icon = icon("check-circle"),
      color = cor
    )
  })
  
  output$plot_Y <- renderPlotly({
    p <- ggplot(dados(), aes(x = t, y = Y, color = cenario)) +
      geom_line(linewidth = 1.1) +
      labs(x = "Período", y = "Produto agregado", color = "Cenário") +
      theme_minimal(base_size = 13)
    ggplotly(p)
  })
  
  output$plot_setores <- renderPlotly({
    df <- dados() %>%
      select(t, cenario, Y_T, Y_M) %>%
      pivot_longer(cols = c(Y_T, Y_M), names_to = "setor", values_to = "produto") %>%
      mutate(setor = recode(setor, Y_T = "Setor tradicional", Y_M = "Setor moderno"))
    
    p <- ggplot(df, aes(x = t, y = produto, color = cenario, linetype = setor)) +
      geom_line(linewidth = 1.05) +
      labs(x = "Período", y = "Produto", color = "Cenário", linetype = "Setor") +
      theme_minimal(base_size = 13)
    ggplotly(p)
  })
  
  output$plot_KH <- renderPlotly({
    df <- dados() %>%
      select(t, cenario, K, H) %>%
      pivot_longer(cols = c(K, H), names_to = "variavel", values_to = "valor") %>%
      mutate(variavel = recode(variavel, K = "Capital físico", H = "Capital humano"))
    
    p <- ggplot(df, aes(x = t, y = valor, color = cenario, linetype = variavel)) +
      geom_line(linewidth = 1.05) +
      labs(x = "Período", y = "Estoque", color = "Cenário", linetype = "Variável") +
      theme_minimal(base_size = 13)
    ggplotly(p)
  })
  
  output$plot_AM <- renderPlotly({
    p <- ggplot(dados(), aes(x = t, y = A_M, color = cenario)) +
      geom_line(linewidth = 1.1) +
      labs(x = "Período", y = "Produtividade do setor moderno", color = "Cenário") +
      theme_minimal(base_size = 13)
    ggplotly(p)
  })
  
  output$plot_diferencas <- renderPlotly({
    df <- dados() %>%
      select(t, cenario, Y, Y_M, H, A_M, Bem_Estar_Liquido) %>%
      pivot_wider(names_from = cenario, values_from = c(Y, Y_M, H, A_M, Bem_Estar_Liquido)) %>%
      transmute(
        t,
        Produto = `Y_Com política industrial` - `Y_Sem política industrial`,
        `Produto moderno` = `Y_M_Com política industrial` - `Y_M_Sem política industrial`,
        `Capital humano` = `H_Com política industrial` - `H_Sem política industrial`,
        `Produtividade moderna` = `A_M_Com política industrial` - `A_M_Sem política industrial`,
        `Bem-estar líquido` = `Bem_Estar_Liquido_Com política industrial` - `Bem_Estar_Liquido_Sem política industrial`
      ) %>%
      pivot_longer(-t, names_to = "variavel", values_to = "diferenca")
    
    p <- ggplot(df, aes(x = t, y = diferenca, color = variavel)) +
      geom_hline(yintercept = 0, linetype = "dashed") +
      geom_line(linewidth = 1.05) +
      labs(x = "Período", y = "Diferença", color = "Variável") +
      theme_minimal(base_size = 13)
    ggplotly(p)
  })
  
  output$plot_trabalho <- renderPlotly({
    df <- dados() %>%
      select(t, cenario, L_T, L_M) %>%
      pivot_longer(cols = c(L_T, L_M), names_to = "setor", values_to = "trabalho") %>%
      mutate(setor = recode(setor, L_T = "Trabalho em T", L_M = "Trabalho em M"))
    
    p <- ggplot(df, aes(x = t, y = trabalho, color = cenario, linetype = setor)) +
      geom_line(linewidth = 1.05) +
      labs(x = "Período", y = "Trabalho", color = "Cenário", linetype = "Setor") +
      theme_minimal(base_size = 13)
    ggplotly(p)
  })
  
  output$plot_custos <- renderPlotly({
    df <- dados() %>%
      filter(cenario == "Com política industrial") %>%
      select(t, Custo_Fiscal, Custo_Distorcao) %>%
      pivot_longer(cols = c(Custo_Fiscal, Custo_Distorcao), names_to = "custo", values_to = "valor") %>%
      mutate(custo = recode(custo, Custo_Fiscal = "Custo fiscal", Custo_Distorcao = "Custo de distorção"))
    
    p <- ggplot(df, aes(x = t, y = valor, color = custo)) +
      geom_line(linewidth = 1.05) +
      labs(x = "Período", y = "Custo", color = "Tipo") +
      theme_minimal(base_size = 13)
    ggplotly(p)
  })
  
  output$texto_regra <- renderUI({
    d <- diff_final()
    recomendacao <- ifelse(
      d$ganho_W > 0,
      "a política industrial é recomendável nesta calibração",
      "a política industrial não é recomendável nesta calibração"
    )
    cor <- ifelse(d$ganho_W > 0, "#0b7d3b", "#b00020")
    
    html_regra <- paste0(
      r"---(
      <h3>Regra de decisão</h3>
      <p>A comparação é feita entre o cenário com política industrial e o cenário sem política industrial.</p>
      )---",
      "<p><b>Ganho de produto final:</b> ", round(d$ganho_Y, 2), "</p>",
      "<p><b>Ganho de bem-estar líquido:</b> ", round(d$ganho_W, 2), "</p>",
      "<p><b>Ganho de capital humano:</b> ", round(d$ganho_H, 2), "</p>",
      "<p><b>Ganho de produtividade moderna:</b> ", round(d$ganho_AM, 4), "</p>",
      "<hr>",
      "<h3 style='color:", cor, ";'>Conclusão: ", recomendacao, ".</h3>",
      r"---(
      <p>A política deve ser adotada quando os ganhos produtivos e dinâmicos superam os custos fiscais e as distorções.</p>
      \[
      \Delta Y_M + \Delta A_{M,t+1} > C_F + C_D
      \]
      <p>Incluindo o custo de oportunidade do setor tradicional:</p>
      \[
      \Delta Y_M + \Delta Y_T + \Delta A_{M,t+1} > C_F + C_D
      \]
      <p>Com spillover para o setor tradicional:</p>
      \[
      \Delta Y_M + \Delta Y_T + \Delta A_{M,t+1} + \Delta A_{T,t+1} > C_F + C_D
      \]
      <p>Use os sliders para verificar como capital humano, poupança, desigualdade, aprendizado e subsídio alteram essa conclusão.</p>
      )---"
    )
    
    withMathJax(HTML(html_regra))
  })
  
  output$tabela_resultados <- renderDT({
    dados() %>%
      mutate(across(where(is.numeric), ~ round(.x, 4))) %>%
      datatable(
        options = list(pageLength = 15, scrollX = TRUE),
        rownames = FALSE
      )
  })
}

# ------------------------------------------------------------
# 5. Rodar app
# ------------------------------------------------------------

shinyApp(ui, server)

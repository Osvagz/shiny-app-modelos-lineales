# Librerías
library(shiny)
library(shinydashboard)
library(tidyverse)
library(GGally)
library(car)
library(lmtest)
library(sandwich)
library(performance)
library(broom)
library(gtsummary)
library(ggplot2)
library(MASS)
library(dplyr)
library(ggrepel)
library(ggplot2)
library(ggpubr)
library(robustbase)

datos <- read.csv("peces.txt", sep = " ")
datos$temp <- as.factor(datos$temp)


title_style <- "font-size: 28px; font-weight: bold;"

# Helper para escribir LaTeX de forma limpia
mj <- function(tex) htmltools::HTML(paste0("$$", tex, "$$"))

theory_css <- HTML("
.theory-card{min-height:220px;}
.theory-row .col {padding-right:18px; border-right:1px solid #eee;}
.theory-row .col:last-child {border-right:none;}
.box .box-title{font-weight:700;}
")
# -----------------------------------------------------------------------------
# UI
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "Osvaldo González"),
  dashboardSidebar(
    # --- AGREGADO: Botón de descarga ---
    div(style="padding: 10px;",
        downloadButton("descargar_reporte", "Generar PDF", class = "btn-success", style="width: 100%;")),
      sidebarMenu(
        id = "tabs",
        menuItem("Teoría 1", tabName = "teoria1", icon = icon("book")),
        menuItem("Teoría 2", tabName = "teoria2", icon = icon("book-open")),
      menuItem("Pregunta 1", tabName = "p1", icon = icon("fish")),
      menuItem("Pregunta 2", tabName = "p2", icon = icon("fish")),
      menuItem("Pregunta 3", tabName = "p3", icon = icon("fish")),
      menuItem("Pregunta 4", tabName = "p4", icon = icon("fish")),
      menuItem("Pregunta 5", tabName = "p5", icon = icon("fish")),
      menuItem("Pregunta 6", tabName = "p6", icon = icon("fish")),
      menuItem("Pregunta 7", tabName = "p7", icon = icon("fish")),
      menuItem("Pregunta 8", tabName = "p8", icon = icon("fish"))
    )
  ),
  dashboardBody(
    withMathJax(),
    tags$head(tags$style(theory_css)),
    # --- Estilos suaves (opcional) ---
    tags$head(tags$style(HTML("
      .content-wrapper, .right-side { background: #f7f9fc; }
      .box { border-radius: 14px; }
      .box.box-primary { border-top-color: #1f77b4; }
    "))),
    tags$head(tags$style(HTML(".theory-card{min-height:220px;}"))),
    tabItems(
      
      tabItem(
        tabName = "teoria1",
        tags$style(HTML(".theory-row{margin-bottom:16px}.box{margin-bottom:22px}")),
        
        # ================= CUADRO 1 =================
        box(title = "Cuadro 1 · Supuestos RLM (tests y contraste)",
            status = "primary", solidHeader = TRUE, width = 12,
            
            fluidRow(class = "theory-row",
                     # Linealidad (RESET)
                     column(4,
                            h4("Linealidad de la especificación (RESET)"),
                            tags$b("Test:"), " Ramsey RESET", br(),
                            tags$b("Idea:"), " añadir potencias de ŷ (p.ej., ŷ², ŷ³) y contrastar si aportan señal.",
                            tags$ul(
                              tags$li(tags$b("H₀:"), " el modelo está bien especificado (lineal en parámetros)."),
                              tags$li(tags$b("H₁:"), " faltan no linealidades / mala especificación.")
                            ),
                            tags$b("Estadístico: "),
                            mj("F = \\dfrac{(RSS_R - RSS_{NR})/q}{RSS_{NR}/(n-p-q)}"),
                            tags$ul(
                              tags$li(mj("RSS_R:"), " suma de cuadrados residual del modelo restringido (sin potencias)."),
                              tags$li(mj("RSS_{NR}:"), " del modelo no restringido (con potencias de ŷ)."),
                              tags$li(mj("n:"), " tamaño muestral; ", mj("p:"), " nº de parámetros del modelo base (incluye intercepto); ",
                                      mj("q:"), " nº de términos añadidos.")
                            ),
                            tags$b("Decisión:"), " rechazar H₀ si p-valor(F) < α.", br(),
                            tags$small(em("Cita: Ramsey, J. B. (1969). Tests for Specification Errors in Classical Linear Least Squares Regression Analysis. ",
                                          "Journal of the Royal Statistical Society: Series B, 31(2), 350–371."))
                     ),
                     
                     # Media cero
                     column(4,
                            h4("Media cero de los residuos"),
                            tags$b("Test:"), " t de una muestra (solo útil si no hay intercepto).", br(),
                            tags$b("Idea:"), " verificar ", mj("E(e)=0"), "; con intercepto, ", mj("\\sum e_i = 0"),
                            " por construcción.",
                            tags$b("Estadístico: "), mj("t = \\bar e / (s_e / \\sqrt{n})"),
                            tags$ul(
                              tags$li(mj("\\bar e:"), " media de los residuos."),
                              tags$li(mj("s_e:"), " desviación estándar de los residuos."),
                              tags$li(mj("n:"), " tamaño muestral.")
                            ),
                            tags$b("Decisión:"), " rechazar H₀ si p-valor < α.", br(),
                            tags$small(em("Cita: Montgomery, D. C., Peck, E. A., & Vining, G. (2012). ",
                                          "Introduction to Linear Regression Analysis (5th ed.). Wiley."))
                     ),
                     
                     # Homocedasticidad (BP)
                     column(4,
                            h4("Homogeneidad de varianza (Breusch–Pagan)"),
                            tags$ul(
                              tags$li(tags$b("H₀:"), " Var(eᵢ)=σ² constante."),
                              tags$li(tags$b("H₁:"), " Var(eᵢ) depende de X (heterocedasticidad).")
                            ),
                            tags$b("Estadístico: "), mj("\\text{BP} = n\\,R^2_{aux} \\sim \\chi^2_k"),
                            tags$ul(
                              tags$li(mj("R^2_{aux}:"), " R² de la regresión auxiliar ", mj("e_i^2 ~ X.")),
                              tags$li(mj("k:"), " nº de predictores en la regresión auxiliar."),
                              tags$li(mj("n:"), " tamaño muestral.")
                            ),
                            tags$b("Decisión:"), " rechazar H₀ si p-valor(χ²) < α.", br(),
                            tags$small(em("Cita: Breusch, T. S., & Pagan, A. R. (1979). A Simple Test for Heteroscedasticity...",
                                          "Econometrica, 47(5), 1287–1294."))
                     )
            ),
            
            fluidRow(class = "theory-row",
                     # Shapiro–Wilk
                     column(6,
                            h4("Normalidad de residuos (Shapiro–Wilk)"),
                            tags$ul(
                              tags$li(tags$b("H₀:"), " e ~ Normal(0, σ²)."),
                              tags$li(tags$b("H₁:"), " no-normalidad.")
                            ),
                            tags$b("Estadístico: "), mj("W"),
                            tags$ul(
                              tags$li("El p-valor se obtiene de la distribución de ", mj("W"), "."),
                              tags$li("Usar QQ-plot para ver colas y asimetrías.")
                            ),
                            tags$b("Decisión:"), " rechazar H₀ si p-valor < α.", br(),
                            tags$small(em("Cita: Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality. ",
                                          "Biometrika, 52(3–4), 591–611."))
                     ),
                     
                     # Durbin–Watson
                     column(6,
                            h4("Independencia (Durbin–Watson)"),
                            tags$ul(
                              tags$li(tags$b("H₀:"), mj("\\rho_1=0")),
                              tags$li(tags$b("H₁:"), mj("\\rho_1\\neq 0"))
                            ),
                            tags$b("Estadístico: "),
                            mj("DW = \\dfrac{\\sum_{i=2}^n (e_i-e_{i-1})^2}{\\sum_{i=1}^n e_i^2} \\approx 2(1-\\hat\\rho_1)"),
                            tags$ul(
                              tags$li(mj("e_i:"), " residuos del modelo."),
                              tags$li(mj("\\rho_1:"), " autocorrelación de orden 1."),
                              tags$li(mj("n:"), " tamaño muestral.")
                            ),
                            tags$b("Decisión:"), "Valores cercanos a 2 ⇒ independencia ", br(),
                            tags$small(em("Cita: Durbin, J., & Watson, G. S. (1950). Testing for serial correlation in least squares regression. ",
                                          "Biometrika, 37(3/4), 409–428."))
                     )
            )
        ),
        
        # ================= CUADRO 2 =================
        box(title = "Cuadro 2 · Criterios de comparación de modelos",
            status = "primary", solidHeader = TRUE, width = 12,
            
            fluidRow(class = "theory-row",
                     column(4,
                            h4("AIC"),
                            tags$b("Idea:"), " compromiso ajuste–complejidad.",
                            mj("\\mathrm{AIC}=n\\ln(\\mathrm{RSS}/n)+2p= -2\\log L+2p"),
                            tags$ul(
                              tags$li(mj("n:"), " tamaño muestral; ", mj("p:"), " nº de parámetros."),
                              tags$li(mj("RSS:"), " residual sum of squares; ", mj("L:"), " verosimilitud.")
                            ),
                            tags$b("Regla:"), " menor es mejor.", br(),
                            tags$small(em("Cita: Akaike, H. (1974). A new look at the statistical model identification. ",
                                          "IEEE Trans. Automatic Control, 19(6), 716–723."))
                     ),
                     column(4,
                            h4("BIC"),
                            tags$b("Idea:"), " penaliza más la complejidad.",
                            mj("\\mathrm{BIC}=n\\ln(\\mathrm{RSS}/n)+p\\ln n = -2\\log L + p\\ln n"),
                            tags$ul(
                              tags$li(mj("n:"), " tamaño muestral; ", mj("p:"), " nº de parámetros.")
                            ),
                            tags$b("Regla:"), " menor es mejor.", br(),
                            tags$small(em("Cita: Schwarz, G. (1978). Estimating the dimension of a model. ",
                                          "Annals of Statistics, 6(2), 461–464."))
                     ),
                     column(4,
                            h4("C", tags$small("p"), " de Mallows"),
                            tags$b("Idea:"), " sesgo–varianza vs. modelo completo.",
                            mj("C_p = \\dfrac{RSS_p}{\\hat\\sigma^2_{full}} - (n - 2p)"),
                            tags$ul(
                              tags$li(mj("RSS_p:"), " RSS del submodelo con p parámetros."),
                              tags$li(mj("\\hat\\sigma^2_{full}:"), " MSE del modelo grande (de referencia)."),
                              tags$li(mj("n, p:"), " tamaño muestral y nº de parámetros del submodelo.")
                            ),
                            tags$b("Regla:"), " cercano a p; menor es mejor.", br(),
                            tags$small(em("Cita: Mallows, C. L. (1973). Some comments on Cp. Technometrics, 15(4), 661–675."))
                     )
            ),
            
            fluidRow(class = "theory-row",
                     column(6,
                            h4("PRESS (LOOCV)"),
                            mj("\\mathrm{PRESS}=\\sum_{i=1}^n \\left( \\dfrac{e_i}{1-h_{ii}} \\right)^2"),
                            tags$ul(
                              tags$li(mj("e_i:"), " residuo ordinario; ", mj("h_{ii}:"), " leverage (diagonal de H).")
                            ),
                            tags$b("Regla:"), " menor es mejor.", br(),
                            tags$small(em("Cita: Weisberg, S. (2005). Applied Linear Regression (3rd ed.). Wiley."))
                     ),
                     column(6,
                            h4(HTML("R"), tags$small("2"), " ajustado"),
                            mj("R^2_{aj} = 1 - (1-R^2)\\dfrac{n-1}{n-p}"),
                            tags$ul(
                              tags$li(mj("R^2:"), " coeficiente de determinación."),
                              tags$li(mj("n, p:"), " tamaño muestral y nº de parámetros.")
                            ),
                            tags$b("Regla:"), " mayor es mejor.", br(),
                            tags$small(em("Cita: Kutner, M. H., Nachtsheim, C. J., Neter, J., & Li, W. (2005). ",
                                          "Applied Linear Statistical Models (5th ed.). McGraw-Hill."))
                     )
            )
        ),
        
        # ================= CUADRO 3 =================
        box(title = "Cuadro 3 · Multicolinealidad: VIF y matriz de correlación",
            status = "primary", solidHeader = TRUE, width = 12,
            
            fluidRow(class = "theory-row",
                     column(6,
                            h4("VIF"),
                            mj("VIF_j = \\dfrac{1}{1-R_j^2}"),
                            tags$ul(
                              tags$li(mj("R_j^2:"), " R² al regredir ", mj("X_j"), " sobre las demás X."),
                              tags$li("Reglas: ≤ 5 baja/moderada; ≥ 10 problemática.")
                            ),
                            tags$small(em("Cita: Montgomery, D. C., Peck, E. A., & Vining, G. (2012). ",
                                          "Introduction to Linear Regression Analysis (5th ed.). Wiley."))
                     ),
                     column(6,
                            h4("Matriz de correlación"),
                            tags$ul(
                              tags$li(HTML("<b>Pearson</b> (lineal), <b>Spearman</b> (rangos), <b>Kendall</b> (tau).")),
                              tags$li("Correlaciones altas sugieren colinealidad.")
                            ),
                            tags$small(em("Cita: Friendly, M., & Meyer, D. (2016). Discrete Data Analysis with R. CRC Press."))
                     )
            )
        )
      ),
      
    
      
      
      tabItem(
        tabName = "teoria2",
        
        # ================= CUADRO 4 =================
        box(title = "Cuadro 4 · Normalidad y Homocedasticidad",
            status = "primary", solidHeader = TRUE, width = 12,
            fluidRow(
              column(6,
                     h4("Shapiro–Wilk"),
                     mj("W"),
                     tags$ul(
                       tags$li("Evalúa normalidad de los residuos; p-valor pequeño ⇒ no normalidad.")
                     ),
                     tags$small(em("Cita: Shapiro & Wilk (1965), Biometrika."))
              ),
              column(6,
                     h4("Breusch–Pagan"),
                     mj("\\text{BP}=nR^2_{aux} \\sim \\chi^2_k"),
                     tags$ul(
                       tags$li(mj("R^2_{aux}:"), " R² de la regresión auxiliar ", mj("e_i^2 ~ X"), "; ",
                               mj("k:"), " nº de predictores; ", mj("n:"), " tamaño muestral.")
                     ),
                     tags$small(em("Cita: Breusch & Pagan (1979), Econometrica."))
              )
            )
        ),
        
        # ================= CUADRO 5 =================
        box(title = "Cuadro 5 · Observaciones influyentes",
            status = "primary", solidHeader = TRUE, width = 12,
            
            fluidRow(
              column(3,
                     h4("Distancia de Cook "),
                     tags$b("Idea:"), " impacto global de eliminar la observación i.", br(),
                     mj("D_i = \\frac{e_i^2}{p\\,\\hat\\sigma^2}\\,\\frac{h_{ii}}{(1-h_{ii})^2}"),
                     tags$ul(
                       tags$li(mj("e_i:"), " residuo; ", mj("h_{ii}:"), " leverage; ", mj("\\hat\\sigma^2:"), " MSE."),
                       tags$li(mj("p:"), " nº total de parámetros (incluye intercepto).")
                     ),
                     tags$em("Umbral recomendado: "), mj("D_i > \\dfrac{4}{\\,n - p - 1\\,}"),
                     tags$small(em("Cita: Cook, R. D. (1977). Detection of influential observation in linear regression. ",
                                   "Technometrics, 19(1), 15–18."))
              ),
              
              column(3,
                     h4("DFFITS"),
                     tags$b("Idea:"), " cambio en su valor ajustado por dejar fuera i.", br(),
                     mj("\\mathrm{DFFITS}_i = \\frac{\\hat y_i-\\hat y_i^{(-i)}}{\\hat\\sigma_{(-i)}\\sqrt{h_{ii}}}"),
                     mj("= \\frac{e_i}{\\hat\\sigma\\sqrt{1-h_{ii}}}\\sqrt{\\frac{h_{ii}}{1-h_{ii}}}"),
                     tags$ul(
                       tags$li(mj("\\hat y_i^{(-i)}:"), " ajuste sin la observación i."),
                       tags$li(mj("h_{ii}:"), " leverage; ", mj("\\hat\\sigma_{(-i)}:"), " MSE sin i.")
                     ),
                     tags$em("Umbral práctico: "), mj("\\big|\\mathrm{DFFITS}_i\\big| > 2\\sqrt{p/n}"),
                     tags$small(em("Cita: Belsley, D. A., Kuh, E., & Welsch, R. E. (1980). ",
                                   "Regression Diagnostics. Wiley."))
              ),
              
              column(3,
                     h4("DFBETAS"),
                     tags$b("Idea:"), " cambio relativo en ", mj("\\beta_j"), " al eliminar i.", br(),
                     mj("\\mathrm{DFBETAS}_{ij}=\\dfrac{\\hat\\beta_j-\\hat\\beta_j^{(-i)}}{SE_{(-i)}(\\hat\\beta_j)}"),
                     tags$em("Umbral práctico: "), mj("\\big|\\mathrm{DFBETAS}_{ij}\\big| > 2/\\sqrt{n}"),
                     tags$small(em("Cita: Belsley et al. (1980), Wiley."))
              ),
              
              column(3,
                     h4("COVRATIO"),
                     tags$b("Idea:"), " efecto de i sobre la precisión global (volumen de la covarianza).", br(),
                     mj("\\mathrm{COVRATIO}_i=\\dfrac{\\det\\{\\text{Cov}(\\hat\\beta)_{(-i)}\\}}{\\det\\{\\text{Cov}(\\hat\\beta)\\}}"),
                     tags$em("Regla: "), mj("\\big|\\mathrm{COVRATIO}_i-1\\big| > 3p/n"),
                     tags$ul(
                       tags$li(mj("\\text{Cov}(\\hat\\beta)_{(-i)}:"), " matriz de covarianzas sin i; ",
                               mj("p:"), " nº de parámetros; ", mj("n:"), " tamaño muestral.")
                     ),
                     tags$small(em("Cita: Belsley et al. (1980), Wiley."))
              )
            ),
            
            fluidRow(
              column(12,
                     tags$ul(
                       tags$li(HTML("<b>Leverage alto</b> (p.ej., "),'h\u2095\u2095',HTML(" > 2p/n) no implica influencia por sí mismo.")),
                       tags$li("Cruzar Cook, DFFITS, DFBETAS, COVRATIO y el contexto sustantivo antes de decidir.")
                     )
              )
            )
        ),
        
        # ================= CUADRO 6 =================
        box(title = "Cuadro 6 · Distancia de Mahalanobis",
            status = "primary", solidHeader = TRUE, width = 12,
            fluidRow(
              column(12,
                     mj("D^2(x)=(x-\\mu)^\\top \\Sigma^{-1}(x-\\mu)"),
                     tags$ul(
                       tags$li(HTML("Si  \\(x\\sim\\mathcal N_p(\\mu,\\Sigma)\\) entonces \\(D^2\\sim\\chi^2_p\\).")),
                       tags$li("Umbral típico: χ²(p, 0.95/0.99)."),
                       tags$li(mj("\\mu,\\Sigma:"), " media y matriz de covarianzas multivariadas; ", mj("p:"), " dimensión.")
                     ),
                     tags$small(em("Cita: De Maesschalck, R., Jouan-Rimbaud, D., & Massart, D. L. (2000). ",
                                   "The Mahalanobis distance. Chemometrics and Intelligent Laboratory Systems, 50(1), 1–18."))
              )
            )
        )
      ),
      
      
      
    
    
      

      
            
                    
  tabItem(tabName = "p1",
          uiOutput("intro_contexto"),
          # Pregunta 1
          tags$h3(
            "Pregunta 1: Obtenga gráficos para explorar la asociación entre el largo de los peces y sus potenciales predictores. Comente.",
            style = title_style
          ),
          
          
                      
              fluidRow(
                box(title = "Largo promedio por temperatura (IC95%)",
                    status = "primary", solidHeader = TRUE, width = 12,
                    plotOutput("p1_g1", height = "380px")),
                
                uiOutput("p1_obs_ic95")
              ),
              fluidRow(
                box(title = "Distribución del largo por temperatura ",
                    status = "primary", solidHeader = TRUE, width = 7,
                    plotOutput("p1_g2", height = "420px")),
                
                
                box(title = "Resumen numérico por temperatura",
                    status = "primary", solidHeader = TRUE, width = 5,
                    tableOutput("p1_tab_resumen")),
                uiOutput("p1_obs_box_tabla")
                
              ),
          
          
          fluidRow(
            box(title = "Histograma y boxplot del largo de los peces",
                status = "primary", solidHeader = TRUE, width = 12,
                plotOutput("p1_hist_box", height = "420px")),
            
            uiOutput("p1_obs_hist_box")
          ),
          
          # Matriz de correlaciones 
          fluidRow(
            box(title = "P1 · Matriz de correlaciones",
                status = "primary", solidHeader = TRUE, width = 12,
                plotOutput("p1_corr", height = "520px")),
            
            uiOutput("p1_obs_corr")
          )
          
          
          
      ),
    
    tabItem(tabName = "p2",
            tags$h3(
              "Pregunta 2: Verifique que las selecciones forward y backward entregan el mismo modelo en este problema (recuerde que esto no es siempre así). Utilice significancia 5%.",
              style = title_style
            ),
            
            # Fila 1: tres cajas ocupando 4/12 cada una 
            fluidRow(
              valueBoxOutput("p2_best_adjr2", width = 4),
              valueBoxOutput("p2_best_cp",    width = 4),
              valueBoxOutput("p2_best_press", width = 4)
            ),
            # Fila 2: dos cajas mitad y mitad
            fluidRow(
              valueBoxOutput("p2_best_aic", width = 6),
              valueBoxOutput("p2_best_bic", width = 6)
            ),
            fluidRow(
              box(title = "Criterios de selección (AIC, BIC, R² ajustado, Cp, PRESS)",
                  status = "primary", solidHeader = TRUE, width = 12,
                  tableOutput("p2_criterios")),
              
              uiOutput("p2_obs_criterios")
            ),
            fluidRow(
              box(title = "Resumen modelo FORWARD", status = "primary",
                  solidHeader = TRUE, width = 6, collapsible = TRUE,
                  verbatimTextOutput("p2_sum_forward", placeholder = TRUE)),
              box(title = "Resumen modelo BACKWARD", status = "primary",
                  solidHeader = TRUE, width = 6, collapsible = TRUE,
                  verbatimTextOutput("p2_sum_backward", placeholder = TRUE)),
              uiOutput("p2_obs_modelo")
            )
    ),
    
    
    # --- UI: Pregunta 3 
    tabItem(tabName = "p3",
            tags$h3(
              "Pregunta 3: Ajuste el modelo seleccionado. Realice un análisis de los supuestos del modelo: especificación de la media, homocedasticidad, normalidad, presencia de outliers. En caso de existir outliers, identifíquelos en un gráfico del largo de los peces versus su edad.",
              style = title_style
            ),
            
            
            
            fluidRow(
              box(title = "QQ-plot residuos estandarizados",
                  status = "primary", solidHeader = TRUE, width = 6,
                  plotOutput("p3_qq", height = "360px")),
              box(title = "Normalidad de residuos estandarizados (Shapiro–Wilk)",
                  status = "primary", solidHeader = TRUE, width = 6,
                  verbatimTextOutput("p3_shapiro")),
            
            
            p3_txt_normalidad <- tags$div(
              h4("Hipótesis — Normalidad de los residuos"),
              tags$p(HTML("<b>Prueba de Shapiro–Wilk</b>")),
              tags$ul(
                tags$li(HTML("<b>H\u2080:</b> los residuos estandarizados provienen de una distribución <i>Normal(0, σ²)</i>.")),
                tags$li(HTML("<b>H\u2081:</b> los residuos <u>no</u> provienen de una distribución normal."))
              )),
              
              p3_txt_normalidad <- tags$div(
                h4("Interpretación — Normalidad de los residuos"),
                tags$p(HTML(
                  "• El QQ-plot muestra los puntos bastante alineados con la diagonal, con leves desvíos en colas. ",
                  "Esto sugiere que la distribución de los residuos estandarizados es ≈ normal.<br>",
                  "• La prueba de <b>Shapiro–Wilk</b> entrega W = 0.960 y <b>p = 0.133</b> (> 0.05). ",
                  "Por lo tanto, <b>no hay evidencia estadística para rechazar la normalidad</b> de los residuos.<br>",
                  "→ Conclusión: la suposición de normalidad es <b>razonable</b> para el modelo."
                ))
              ),
              
           
              box(title = "Residuos estandarizados vs valores ajustados",
                  status = "primary", solidHeader = TRUE, width = 6,
                  plotOutput("p3_resfit", height = "360px")),
              box(title = "Scale–Location (|residuos| vs ajustados)",
                  status = "primary", solidHeader = TRUE, width = 6,
                  plotOutput("p3_scaleloc", height = "360px")
                  ),
            box(title = "Prueba Breusch–Pagan",
                status = "primary", solidHeader = TRUE, width = 12,
                verbatimTextOutput("p3_bp")),
            p3_txt_homocedasticidad <- tags$div(
              h4("Hipótesis" ),
              tags$p(HTML("<b>Prueba de Breusch–Pagan (studentized)</b>")),
              tags$ul(
                tags$li(HTML("<b>H\u2080:</b> <i>Var(eᵢ) = σ²</i> (constante; no depende de los regresores).")),
                tags$li(HTML("<b>H\u2081:</b> <i>Var(eᵢ)</i> depende de X (heterocedasticidad)."))
              ),
            p3_txt_homocedasticidad <- tags$div(
              h4("Interpretación — Homogeneidad de varianza (homocedasticidad)"),
              tags$p(HTML(
                "• En <b>Residuos vs Ajustados</b> no se observa un embudo claro; la banda azul insinúa leves curvaturas, ",
                "pero sin patrón sistemático fuerte de varianza creciente/disminuyente.<br>",
                "• En <b>Scale–Location</b> (|residuos| vs ajustados) la línea media es relativamente plana; ",
                "no se aprecia una tendencia marcada que indique cambio de dispersión.<br>",
                "• La prueba de <b>Breusch–Pagan</b> reporta BP = 2.963 y <b>p = 0.564</b> (> 0.05). ",
                "Esto <b>no</b> entrega evidencia de heterocedasticidad.<br>",
                "→ Conclusión: la <b>varianza constante</b> de los errores es compatible con los datos."
              ))
            )
            )
            ),
    
          fluidRow(
              
              box(title = "Factor de Inflación de Varianza (VIF)",
                  status = "primary", solidHeader = TRUE, width = 12,
                  tableOutput("p3_vif"))
            ),
          p3_txt_vif <- tags$div(
            h4("Interpretación — Multicolinealidad (VIF)"),
            tags$p(HTML(
              "• Se evalúan <b>edad</b> y <b>tanque (temp)</b> en el modelo.<br>",
              "• Los valores <b>GVIF</b> y <b>VIF (ajustado)</b> son ≈ <b>1.00</b> en todas las variables.<br>",
              "• Regla práctica: VIF &le; 5 indica colinealidad baja (y &le; 10, tolerable). Aquí están cerca de 1.<br>",
              "→ Conclusión: <b>no hay señales de multicolinealidad</b>; las variables aportan información distinta."
            )),
            
            box(title = "Especificación (RESET) ",
                status = "primary", solidHeader = TRUE, width = 12,
                tags$ul(
                  tags$li(tags$b("H₀:"), " el modelo está bien especificado (lineal en parámetros)."),
                  tags$li(tags$b("H₁:"), " faltan términos no lineales / mala especificación.")
                ),
                
                verbatimTextOutput("p3_reset"),
                p3_txt_reset <- tags$div(
                  h4("Interpretación — Especificación del modelo (RESET)"),
                  tags$p(HTML(
                    "• <b>Hipótesis</b>: H<sub>0</sub> “el modelo está bien especificado (lineal en parámetros)”; ",
                    "H<sub>1</sub> “faltan no linealidades / mala especificación”.<br>",
                    "• El test RESET arroja <b>p = 0.002241</b> (&lt; 0.05), por lo que <b>se rechaza H<sub>0</sub></b>.<br>",
                    "• <b>Conclusión</b>: hay evidencia de que la forma funcional lineal es insuficiente; ",
                    "conviene <b>añadir términos no lineales</b>."
                  ))
                )    
            ),
            
            box(title = "Independencia (Durbin–Watson) ",
                status = "primary", solidHeader = TRUE, width = 12,
                tags$ul(
                  tags$li(tags$b("H₀:"), HTML("&rho;<sub>1</sub> = 0 (sin autocorrelación de orden 1)")),
                  tags$li(tags$b("H₁:"), HTML("&rho;<sub>1</sub> &ne; 0"))
                ),
                
                verbatimTextOutput("p3_dw"),
                p3_txt_dw <- tags$div(
                  h4("Interpretación — Independencia de errores (Durbin–Watson)"),
                  tags$p(HTML(
                    "• <b>Hipótesis</b>: H<sub>0</sub> “ρ<sub>1</sub>=0 (sin autocorrelación de orden 1)”; ",
                    "H<sub>1</sub> “ρ<sub>1</sub>≠0”.<br>",
                    "• El estadístico DW = <b>0.4327</b> (valores cercanos a 2 indican independencia) y ",
                    "el <b>p-valor ≈ 2.11×10<sup>−13</sup></b> ⇒ <b>se rechaza H<sub>0</sub></b> con evidencia de ",
                    "<b>autocorrelación positiva</b>.<br>",
                    "• <b>Conclusión</b>: los residuos muestran dependencia seriada. Si el orden temporal es relevante, ",
                    "puede considerarse ajustar la especificación (p. ej., incluir términos que capten la dinámica, ",
                    "bloques por tiempo/medición, o usar errores correlacionados)."
                  ))
                )    
                
            ),
            
            box(title = "Media cero de los residuos ",
                status = "primary", solidHeader = TRUE, width = 12,
                uiOutput("p3_media_cero")
            ),
            p3_txt_media0 <- tags$div(
              h4("Interpretación — Media cero de los residuos"),
              tags$p(HTML(
                "• <b>Hipótesis</b>: H<sub>0</sub> “E(e)=0”; H<sub>1</sub> “E(e)≠0”.<br>",
                "• Con <b>intercepto</b> en el modelo se cumple <code>∑e<sub>i</sub>=0</code> por construcción; ",
                "en tus datos, n = 44, media(e) ≈ <b>0.0000</b> y ∑e ≈ −1.17×10<sup>−14</sup>.<br>",
                "• <b>Conclusión</b>: la condición de media cero se satisface."
              ))
            )
          ),
            # --- P3: Outliers bivariados por Mahalanobis (χ² df=2) ---
            fluidRow(
              box(title = "Outliers bivariados (edad vs largo) — Mahalanobis (χ², df=2, 0.95)",
                  status = "primary", solidHeader = TRUE, width = 12,
                  plotOutput("p3_maha_biv_plot", height = "380px"))
            ),
          p3_txt_mahalanobis <- tags$div(
            h4("Interpretación — Outliers bivariados (Mahalanobis)"),
            tags$p(HTML(
              "• Se analizan <b>edad</b> y <b>largo</b> en conjunto. El umbral de referencia es &chi;<sup>2</sup>(df=2, 0.95) = 5.99.<br>",
              "• La observación <b>#44</b> aparece sobre el umbral (marcada en rojo), por lo que es un <b>posible outlier bivariado</b>.<br>",
              "• Esto no invalida el modelo por sí solo, pero sugiere <b>revisar el registro</b> (valor atípico, error de medición, ",
              "o un pez/condición realmente inusual) y, si corresponde, analizar sensibilidad del ajuste al excluirla.<br>",
              "→ Conclusión: existe <b>al menos un candidato a observación influyente</b> en el plano edad–largo (ID 44)."
            ))
          )
            
            
            
    ),
    
    
      
      # ----------------- P4 -----------------
    
  tabItem(tabName = "p4",
          tags$h3(
            "Pregunta 4: Realice un análisis para determinar si existen observaciones influyentes. ¿Existen observaciones para las que se debiese analizar su exclusión en el ajuste del modelo? Discuta (puede utilizar nuevos gráficos para apoyar sus observaciones).",
            style = title_style
          ),
          fluidRow(
            box(title = "DFITS por observación",
                status = "primary", solidHeader = TRUE, width = 4,
                plotOutput("p4_dfits_rank", height = "320px")),
            box(title = "COVRATIO por observación",
                status = "primary", solidHeader = TRUE, width = 4,
                plotOutput("p4_covratio_rank", height = "320px")),
            box(title = "DFBETAS — Nº de coeficientes sobre el corte",
                status = "primary", solidHeader = TRUE, width = 4,
                plotOutput("p4_dfb_rank", height = "320px"))
          ),
          # Fila 1: ranking Cook + scatter con influyentes 
          fluidRow(
            box(title = "Cook — ranking (mayor a menor)",
                status = "primary", solidHeader = TRUE, width = 6,
                plotOutput("p4_cook_rank", height = "360px")),
            box(title = "Largo vs Edad — influyentes (según Cook)",
                status = "primary", solidHeader = TRUE, width = 6,
                plotOutput("p4_plot_scatter", height = "360px"))
          ),
          uiOutput("p4_interpretacion")
          
          
          

          
          
  ),
  
      # ----------------- P5 -----------------
    tabItem(tabName = "p5",
            tags$h3(
              HTML(
                "Pregunta 5: Alternativamente, se propone ajustar un modelo cuadrático a los datos.<br>",
                "Para ello, defina un nuevo predictor, <code>edad2 = edad^2</code>, y ajuste el modelo:<br>",
                "<code>largo ~ edad + edad2 + temp</code>."
              ),
              style = title_style
            ),
            
            fluidRow(
              valueBoxOutput("p5_best_aic"),
              valueBoxOutput("p5_best_bic"),
              valueBoxOutput("p5_best_adjr2")
            ),
            fluidRow(
              valueBoxOutput("p5_best_cp"),
              valueBoxOutput("p5_best_press")
            ),
            fluidRow(
              box(title = "Comparación de modelos ",
                  status = "primary", solidHeader = TRUE, width = 12,
                  tableOutput("p5_tab_criterios")),
              uiOutput("p5_obs_criterios")
            ),
            fluidRow(
              box(title = "Resumen modelo lineal (backward)",
                  status = "primary", solidHeader = TRUE, width = 6, collapsible = TRUE,
                  verbatimTextOutput("p5_sum_bwd")),
              box(title = "Resumen modelo cuadrático (edad + edad^2 + temp)",
                  status = "primary", solidHeader = TRUE, width = 6, collapsible = TRUE,
                  verbatimTextOutput("p5_sum_quad")),
              uiOutput("p5_obs_modelo")
              
              )
              
            ),
            
     
    
      # ----------------- P6 -----------------
    
    tabItem(tabName = "p6",
            tags$h3(
              "Pregunta 6: Realice un análisis de los supuestos del modelo: especificación de la media, homocedasticidad, normalidad, presencia de outliers. En caso de existir outliers, identifíquelos en un gráfico del largo de los peces versus su edad.",
              style = title_style
            ),
            
            fluidRow(
              box(title = "QQ-plot residuos estandarizados (modelo cuadrático)",
                  status = "primary", solidHeader = TRUE, width = 6,
                  plotOutput("p6_qq", height = "360px")),
              box(title = "Normalidad de residuos (Shapiro–Wilk)",
                  status = "primary", solidHeader = TRUE, width = 6,
                  verbatimTextOutput("p6_shapiro")),
              h4("Hipótesis — Normalidad de los residuos"),
              tags$ul(
                tags$li(HTML("<b>H\u2080:</b> los residuos estandarizados provienen de una distribución <i>Normal(0, σ²)</i>.")),
                tags$li(HTML("<b>H\u2081:</b> los residuos <u>no</u> provienen de una distribución normal."))
              ),
              p6_txt_normalidad <- tags$div(
                h4("Interpretación — Normalidad de los residuos (modelo cuadrático)"),
                tags$p(HTML(
                  "• El QQ-plot de residuos estandarizados muestra puntos bien alineados con la diagonal, ",
                  "con desvíos leves en colas.<br>",
                  "• La prueba de <b>Shapiro–Wilk</b> entrega <b>p ≈ 0.61</b> (> 0.05). ",
                  "Por lo tanto, <b>no hay evidencia estadística para rechazar la normalidad</b> de los residuos.<br>",
                  "→ Conclusión: la suposición de normalidad es <b>razonable</b> para el modelo cuadrático."
                ))
              )
              
            ),
            
            
            # Fila extra: Residuos vs Ajustados y Scale–Location
            fluidRow(
              box(title = "Residuos estandarizados vs valores ajustados (modelo cuadrático)",
                  status = "primary", solidHeader = TRUE, width = 6,
                  plotOutput("p6_resfit", height = "360px")),
              box(title = "Scale–Location (√|residuos| vs ajustados)",
                  status = "primary", solidHeader = TRUE, width = 6,
                  plotOutput("p6_scaleloc", height = "360px")),
              box(title = "Heterocedasticidad (Breusch–Pagan)",
                  status = "primary", solidHeader = TRUE, width = 12,
                  verbatimTextOutput("p6_bp")),
              h4("Homogeneidad de varianza (Breusch–Pagan)"),
              tags$ul(
                tags$li(HTML("<b>H\u2080:</b> <i>Var(eᵢ) = σ²</i> (constante; no depende de los regresores).")),
                tags$li(HTML("<b>H\u2081:</b> <i>Var(eᵢ)</i> depende de X (heterocedasticidad)."))
              ),
              p6_txt_homocedasticidad <- tags$div(
                h4("Interpretación — Homogeneidad de varianza (homocedasticidad)"),
                tags$p(HTML(
                  "• En <b>Residuos vs Ajustados</b> la banda LOESS sugiere ondulaciones y cambios de dispersión según el nivel de los ajustados.<br>",
                  "• En <b>Scale–Location</b> (√|residuos| vs ajustados) se aprecia variación en la amplitud, indicando varianza no constante.<br>",
                  "• La prueba de <b>Breusch–Pagan</b> reporta <b>p ≈ 0.0016</b> (< 0.05). ",
                  "Esto <b>sí</b> entrega evidencia de <b>heterocedasticidad</b>.<br>",
                  "→ Conclusión: la varianza de los errores <b>no es constante</b>. ",
                ))
              )
            ),
            
            fluidRow(
              box(title = "Factor de Inflación de Varianza (VIF)",
                  status = "primary", solidHeader = TRUE, width = 11,
                  tableOutput("p6_vif")),
              # 3) Multicolinealidad: GVIF / VIF ajustado
              p6_txt_vif <- tags$div(
                h4("Interpretación — Multicolinealidad (VIF)"),
                tags$p(HTML(
                  "• En el modelo cuadrático se incluyen <b>edad</b> y <b>edad²</b>, que están naturalmente correlacionadas.<br>",
                  "• Se observa <b>GVIF ≈ 19.6</b> para cada una; al ajustar por grados de libertad (GVIF<sup>1/(2·Df)</sup>) ",
                  "resulta un <b>VIF ajustado ≈ 4.43</b> para <b>edad</b> y <b>edad²</b>, mientras que <b>temp</b> ≈ 1.00.<br>",
                  "• Regla práctica: VIF ajustado ≲ 5 indica colinealidad <b>moderada</b> y manejable.<br>",
                  "→ Conclusión: hay colinealidad esperable entre edad y edad², pero es <b>controlable</b>. "
                  
                ))
              ),
              
              # --- P6: bloques UI para los supuestos faltantes ---
              box(title = "Especificación (RESET)",
                  status = "primary", solidHeader = TRUE, width = 12,
                  tags$ul(
                    tags$li(tags$b("H₀:"), " el modelo está bien especificado (lineal en parámetros)."),
                    tags$li(tags$b("H₁:"), " faltan términos no lineales / mala especificación.")
                  ),
                  
                  verbatimTextOutput("p6_reset"),
                  uiOutput("p6_txt_reset")
              ),
              
              box(title = "Independencia (Durbin–Watson)",
                  status = "primary", solidHeader = TRUE, width = 12,
                  tags$ul(
                    tags$li(tags$b("H₀:"), HTML("&rho;<sub>1</sub> = 0 (sin autocorrelación de orden 1)")),
                    tags$li(tags$b("H₁:"), HTML("&rho;<sub>1</sub> &ne; 0"))
                  ),
                  
                  verbatimTextOutput("p6_dw"),
                  uiOutput("p6_txt_dw")
              ),
              
              box(title = "Media cero de los residuos",
                  status = "primary", solidHeader = TRUE, width = 12,
                  uiOutput("p6_media_cero")
              )
              
            ),
            
            # Fila extra: Mahalanobis bivariada
            fluidRow(
              box(title = "Outliers bivariados (edad vs largo) — Mahalanobis (χ², df=2, 0.95)",
                  status = "primary", solidHeader = TRUE, width = 12,
                  plotOutput("p6_maha_biv_plot", height = "380px"))
            ),
            p6_txt_mahalanobis <- tags$div(
              h4("Interpretación — Outliers bivariados (Mahalanobis)"),
              tags$p(HTML(
                "• Se analizan <b>edad</b> y <b>largo</b> en conjunto con umbral de referencia ",
                "&chi;<sup>2</sup>(df=2, 0.95) = 5.99.<br>",
                "• La observación <b>#44</b> aparece por sobre el umbral (marcada en rojo): ",
                "es un <b>posible outlier bivariado/influyente</b>.<br>",
                "→ Conclusión: conviene <b>revisar</b> ese registro (medición, condiciones del tanque) y realizar ",
                "<b>análisis de sensibilidad</b> (con/sin #44)."
              ))
            )
            
     ),
    
      
   
  # ----------------- P7 -----------------
  tabItem(
    tabName = "p7",
    
    tags$h3(
      "Pregunta 7: Realice un análisis para determinar si existen observaciones influyentes. ¿Existen observaciones para las que se debiese analizar su exclusión en el ajuste del modelo? Discuta (puede utilizar nuevos gráficos para apoyar sus observaciones).",
      style = title_style
    ),
    
    # Fila 1: DFITS + COVRATIO + DFBETAS
    fluidRow(
      box(
        title = "DFITS — ranking por |DFITS|",
        status = "primary", solidHeader = TRUE, width = 4,
        plotOutput("p7_dfits_rank", height = "320px")
      ),
      box(
        title = "COVRATIO — distancia a 1 (|COVRATIO−1|)",
        status = "primary", solidHeader = TRUE, width = 4,
        plotOutput("p7_covratio_rank", height = "320px")
      ),
      box(
        title = "DFBETAS — Nº de coeficientes sobre el corte (2/√n)",
        status = "primary", solidHeader = TRUE, width = 4,
        plotOutput("p7_dfb_rank", height = "320px")
      )
    ),
    
    # Fila 2: Cook (ranking) + Dispersión con influyentes por Cook
    fluidRow(
      box(
        title = "Cook — ranking (mayor a menor)",
        status = "primary", solidHeader = TRUE, width = 6,
        plotOutput("p7_cook_rank", height = "360px")
      ),
      box(
        title = "Largo vs Edad — líneas por tanque (cuadrático) e influyentes por Cook",
        status = "primary", solidHeader = TRUE, width = 6,
        plotOutput("p7_plot_scatter", height = "360px")
      ),
      uiOutput("p7_interpretacion")
    )
   
  
    
  
  ),
  
    
      # ----------------- P8 -----------------
    
    tabItem(tabName = "p8",
            tags$h3(
              HTML(
                "Pregunta 8: Obtenga un gráfico del largo de los peces versus su edad que:<br>",
                "&bull; identifique con colores o símbolos la temperatura del tanque a la que corresponde cada observación,<br>",
                "&bull; muestre las curvas ajustadas, distinguiendo la temperatura con los mismos colores o símbolos con que identificó las observaciones,<br>",
                "&bull; identifique la(s) observación(es) cuya exclusión debiese ser analizada.<br>",
                "Extraiga de la figura dos conclusiones globales sobre el ajuste del modelo y la relación entre las variables."
              ),
              style = title_style
            ),
            
            fluidRow(
              valueBoxOutput("p8_best_model"),
              valueBoxOutput("p8_best_aic"),
              valueBoxOutput("p8_best_bic")
            ),
            fluidRow(
              box(title = "Criterios de selección (AIC/BIC): lineal vs. cuadrático",
                  status = "primary", solidHeader = TRUE, width = 12,
                  tableOutput("p8_tab_criterios"))
            ),
            fluidRow(
              box(title = "Coeficientes del modelo seleccionado (IC95%)",
                  status = "primary", solidHeader = TRUE, width = 12,
                  tableOutput("p8_tab_coefs"))
            ),
            fluidRow(
              box(title = "Ajuste del modelo seleccionado: puntos y curva de predicción (por temperatura)",
                  status = "primary", solidHeader = TRUE, width = 12,
                  plotOutput("p8_plot_fit", height = "420px"))
            ),
            fluidRow(
              box(title = "Métricas y supuestos (modelo seleccionado)",
                  status = "primary", solidHeader = TRUE, width = 12,
                  tableOutput("p8_tab_metrics"))
            ),
            uiOutput("p8_txt_conclusiones")
    )  
  
      )    
    )      
)      


server <- function(input, output, session) {
  
  

  # --- Contexto del problema (antes de P1) ---
  output$intro_contexto <- renderUI({
    tags$div(
      class = "well well-sm",
      style = "margin-top:6px;",
      tags$h3("Contexto del problema"),
      tags$p(
        "Se desea explicar el largo de ciertos peces como función de su edad y de la ",
        "temperatura del agua en la que nacen y se desarrollan. Para esto, se realizó ",
        "un experimento con 4 tanques de agua a temperaturas diferentes. Luego del ",
        "nacimiento, se seleccionó un pez de cada tanque cada 14 días y se midió su largo."
      ),
      tags$hr(),
      tags$h4("Variables del estudio"),
      tags$ul(
        tags$li(tags$b("largo (cm): "), "longitud del pez medida en centímetros."),
        tags$li(tags$b("edad (días): "), "edad del pez en días (tiempo transcurrido desde el nacimiento)."),
        tags$li(
          tags$b("temp (factor): "),
          "identifica el tanque/temperatura del agua en el que crece cada pez. ",
          "Se trata como factor con 4 niveles (Tanque 1, 2, 3 y 4)."
        )
      ),
      tags$p(
        tags$em("Nota: "), "la variable ", tags$code("temp"), " se modela como factor; por defecto, ",
        "el Tanque 1 actúa como categoría de referencia en las regresiones."
      )
    )
  })
  
  # --- Helper: test de media cero de residuos ---
  test_media_cero <- function(mod) {
    e <- residuals(mod)
    tiene_intercepto <- any(names(coef(mod)) == "(Intercept)")
    if (tiene_intercepto) {
      # Con intercepto, la suma de residuos es exactamente 0 por construcción
      list(tipo = "intercepto",
           n = length(e),
           media = mean(e),
           suma = sum(e))
    } else {
      tt <- t.test(e, mu = 0)
      list(tipo = "ttest",
           n = length(e),
           media = mean(e),
           t = unname(tt$statistic),
           p = tt$p.value)
    }
  }
  

    

  
  
  # Resumen para barras + IC95%
  p1_sum_temp <- reactive({
    datos %>%
      dplyr::group_by(temp) %>%
      dplyr::summarise(
        n      = dplyr::n(),
        media  = mean(largo, na.rm = TRUE),
        sd     = sd(largo,   na.rm = TRUE),
        se     = dplyr::if_else(n > 1, sd / sqrt(n), NA_real_),
        tcrit  = qt(0.975, df = pmax(n - 1, 1)),
        ic_low = media - tcrit * se,
        ic_high= media + tcrit * se,
        .groups = "drop"
      )
  })
  
  ## ------------------ P1: UNIVARIADO (histograma + boxplot) ------------------
  output$p1_hist_box <- renderPlot({
    # número de bins con regla Freedman–Diaconis 
    bins_fd <- tryCatch(max(5, grDevices::nclass.FD(datos$largo)), error = function(e) 10)
    
    g1 <- ggplot(datos, aes(x = largo)) +
      geom_histogram(bins = bins_fd, fill = "#6baed6", color = "white", alpha = 0.95) +
      labs(x = NULL, y = "Frecuencia", title = NULL) +
      theme_minimal(base_size = 12) +
      theme(plot.margin = margin(5, 20, 0, 20))
    
    g2 <- ggplot(datos, aes(x = largo, y = 1)) +
      geom_boxplot(width = 0.25, fill = "#9ecae1", outlier.color = "#08519c") +
      labs(x = "Largo (cm)", y = NULL) +
      theme_minimal(base_size = 12) +
      theme(axis.text.y = element_blank(),
            panel.grid.major.y = element_blank(),
            panel.grid.minor.y = element_blank(),
            plot.margin = margin(0, 20, 5, 20))
    
    ggpubr::ggarrange(g1, g2, ncol = 1, heights = c(3, 1), align = "v")
  })
  
  ## ------------------ P1: MULTIVARIADO (matriz de correlaciones) -------------
  output$p1_corr <- renderPlot({
    # 1) Solo columnas numéricas
    num_df <- datos %>% dplyr::select(dplyr::where(is.numeric))
    
    # Si no hay suficientes columnas, mensaje amable
    if (ncol(num_df) < 2) {
      return(
        ggplot() + theme_void() +
          annotate("text", x = 0.5, y = 0.5,
                   label = "Se necesita ≥ 2 variables numéricas para la matriz de correlaciones.",
                   size = 5)
      )
    }
    
    # 2) Matriz de correlaciones (pares completos) y reordenamiento por clustering
    C <- cor(num_df, use = "pairwise.complete.obs", method = "pearson")
    # Ordena para agrupar variables relacionadas 
    try({
      d <- as.dist(1 - abs(C))
      o <- hclust(d)$order
      C <- C[o, o]
    }, silent = TRUE)
    
    # 3) Pasar a formato largo para ggplot
    df_long <- as.data.frame(as.table(C))
    names(df_long) <- c("var1", "var2", "corr")
    
    # 4) Heatmap con etiquetas
    ggplot(df_long, aes(var1, var2, fill = corr)) +
      geom_tile(color = "white", linewidth = 0.6) +
      geom_text(aes(label = sprintf("%.2f", corr)), size = 4) +
      scale_fill_gradient2(limits = c(-1, 1), midpoint = 0,
                           low = "#fddbc7", mid = "white", high = "#67a9cf",
                           name = "r (Pearson)") +
      coord_fixed() +
      labs(title = "Matriz de correlaciones (Pearson, pares completos)",
           x = NULL, y = NULL) +
      theme_minimal(base_size = 13) +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid = element_blank(),
        plot.title = element_text(face = "bold", margin = margin(b = 8))
      )
  })
  
  
  
  
  #media, mediana, moda, curtosis, etc.
  output$p1_tab_resumen <- renderTable({
    datos %>%
      dplyr::group_by(temp) %>%
      dplyr::summarise(
        n        = dplyr::n(),
        sd       = sd(largo, na.rm = TRUE),
        IQR      = IQR(largo, na.rm = TRUE),
        curtosis = e1071::kurtosis(largo, type = 2, na.rm = TRUE),
        .groups  = "drop"
      ) %>%
      dplyr::mutate(dplyr::across(-temp, ~round(.x, 3)))
  }, striped = TRUE, bordered = TRUE, digits = 3)
  
  # Barras con etiqueta del promedio y rótulo del IC [low, high] sin superposición
  output$p1_g1 <- renderPlot({
    sum_temp <- p1_sum_temp()
    
    # Padding vertical en función de la escala (para ubicar las etiquetas fuera del IC)
    rng   <- range(c(0, sum_temp$ic_high), na.rm = TRUE)
    pad   <- 0.03 * diff(rng)   # 3% del rango
    pad2  <- 0.06 * diff(rng)   # 6% para el label de la media (encima del IC)
    
    # Texto del intervalo
    sum_temp$ic_label   <- paste0("[", round(sum_temp$ic_low, 1), ", ", round(sum_temp$ic_high, 1), "]")
    sum_temp$y_ic_label <- sum_temp$ic_high + pad
    sum_temp$y_mean_lbl <- sum_temp$ic_high + pad2
    
    ggplot(sum_temp, aes(x = temp, y = media, fill = temp)) +
      geom_col(width = 0.65, alpha = 0.9, show.legend = FALSE) +
      geom_errorbar(aes(ymin = ic_low, ymax = ic_high),
                    width = 0.15, linewidth = 0.7, na.rm = TRUE) +
      # Media por encima del IC (ya no se superpone)
      geom_text(aes(y = y_mean_lbl,
                    label = paste0("x\u0305 = ", round(media, 1))),
                size = 4.1) +
      # Rótulo del intervalo [low, high] justo sobre el bigote superior
      geom_text(aes(y = y_ic_label, label = ic_label),
                size = 3.3) +
      scale_fill_brewer(palette = "Set2") +
      labs(title = "Promedio de largo por temperatura de cada tanque(IC95%)",
           x = "Temperatura de cada tanque ", y = "Largo promedio (cm)") +
      theme_minimal() +
      # Aumento de espacio superior para que quepan ambos textos
      ylim(0, max(sum_temp$y_mean_lbl, na.rm = TRUE) * 1.02)
  })
  
  
  
  output$p1_g2 <- renderPlot({
    # Estadísticos para anotar
    stats <- datos %>%
      dplyr::group_by(temp) %>%
      dplyr::summarise(
        q1      = quantile(largo, 0.25, na.rm = TRUE),
        mediana = median(largo, na.rm = TRUE),
        q3      = quantile(largo, 0.75, na.rm = TRUE),
        .groups = "drop"
      )
    
    ggplot(datos, aes(x = as.factor(temp), y = largo, fill = temp)) +
      geom_boxplot(alpha = 0.85, width = 0.7, outlier.alpha = 0.5, show.legend = FALSE) +
      scale_fill_brewer(palette = "Set2") +
      # Etiquetas Q1 / Mediana / Q3
      geom_text(data = stats, aes(x = temp, y = q1, label = paste0("Q1=", round(q1,1))),
                vjust = 1.4, size = 3.6) +
      geom_text(data = stats, aes(x = temp, y = mediana, label = paste0("Med=", round(mediana,1))),
                vjust = -0.6, fontface = "bold", size = 3.8) +
      geom_text(data = stats, aes(x = temp, y = q3, label = paste0("Q3=", round(q3,1))),
                vjust = -0.6, size = 3.6) +
      labs(x = "Temperatura de cada tanque", y = "Largo",
           title = "Distribución del largo por temperatura ") +
      theme_minimal()
  })
  
  output$p1_obs_ic95 <- renderUI({
    tags$div(
      class = "well well-sm", style = "margin-top: 10px;",
      tags$strong("Interpretación — Promedio por tanque (IC95%):"),
      tags$ul(
        tags$li("Los tanques 1–3 muestran promedios muy similares (≈ 32,2–34,1 cm)."),
        tags$li("El tanque 4 es claramente menor (≈ 24,8 cm)."),
        tags$li("Las “antenas” (IC95%) de 1–3 se superponen; la del tanque 4 queda más abajo, reforzando que allí los peces suelen ser más pequeños.")
      ),
      tags$p(tags$em("Conclusión operativa: si se busca mayor tamaño promedio, los tanques 1–3 son equivalentes; el tanque 4 queda rezagado."))
    )
  })
  
  
  output$p1_obs_box_tabla <- renderUI({
    tags$div(
      class = "well well-sm", style = "margin-top: 10px;",
      tags$strong("Interpretación — Distribución por tanque (boxplots + resumen):"),
      tags$ul(
        tags$li("Medianas: T1 ≈ 35,4 cm; T2 ≈ 40,1 cm; T3 ≈ 39,2 cm; T4 ≈ 30,2 cm. El tanque 4 vuelve a ser el menor."),
        tags$li("Dispersión: T1–T3 tienen IQR ≈ 20–21 cm y sd ≈ 14–14,5 cm (más heterogéneos). T4 tiene IQR ≈ 10,8 cm y sd ≈ 9,1 cm (más homogéneo)."),
        tags$li("Curtosis: 1–3 algo aplanados (negativa); 4 ligeramente más “picudo” (0,371), coherente con su menor variabilidad.")
      ),
      tags$p(tags$em("Conclusión: El Tanque 4 es más parejo pero más pequeño; T1–T3 muestran mayor diversidad y medianas más altas (especialmente T2–T3)."))
    )
  })
  
  
  output$p1_obs_hist_box <- renderUI({
    tags$div(
      class = "well well-sm", style = "margin-top: 10px;",
      tags$strong("Interpretación — Largo total (histograma + boxplot):"),
      tags$ul(
        tags$li("La mayoría de los peces cae entre ~20 y ~50 cm, con mediana global cercana a 33 cm."),
        tags$li("Existen pocos casos extremos; la caja amplia sugiere variabilidad en el conjunto.")
      ),
      tags$p(tags$em("Conclusión: el lote total no es uniforme; la mitad central se ubica aproximadamente entre 30 y 40 cm."))
    )
  })
  
  # --- P1: Interpretación para matriz de correlaciones ---
  output$p1_obs_corr <- renderUI({
    tags$div(
      class = "well well-sm", style = "margin-top: 10px;",
      tags$strong("Interpretación — Matriz de correlaciones (edad vs largo):"),
      tags$ul(
        tags$li("La correlación Pearson ≈ 0,88 entre edad y largo es alta y positiva: a mayor edad, mayor largo de forma consistente.")
      ),
      tags$p(tags$em("Conclusión: La edad explica buena parte del tamaño; conviene incluirla al modelar o comparar tanques."))
    )
  })
  
  
 
  
  
  # --- Server: Pregunta 2 
  
  p2_fit <- reactive({
    req(exists("datos"))
    modelo_completo <- lm(largo ~ edad + temp, data = datos)
    modelo_nulo     <- lm(largo ~ 1, data = datos)
    
    modelo_forward  <- step(modelo_nulo,
                            scope = list(lower = modelo_nulo, upper = modelo_completo),
                            direction = "forward", trace = 0)
    modelo_backward <- step(modelo_completo, direction = "backward", trace = 0)
    
    s2_full <- summary(modelo_completo)$sigma^2  # MSE del modelo completo (para Cp)
    list(fwd = modelo_forward, bwd = modelo_backward, s2_full = s2_full)
  })
  
  # Helper: métricas para un modelo
  p2_metrics <- function(mod, s2_full) {
    n     <- stats::nobs(mod)
    p     <- length(coef(mod))            # incluye intercepto
    rss   <- sum(residuals(mod)^2)
    adjr2 <- summary(mod)$adj.r.squared
    h     <- hatvalues(mod)
    press <- sum((residuals(mod)/(1 - h))^2)
    cp    <- rss / s2_full - (n - 2*p)
    c(AIC = AIC(mod), BIC = BIC(mod), AdjR2 = adjr2, Cp = cp, PRESS = press)
  }
  
  # --- Tabla de criterios (ahora con R²) ---
  output$p2_criterios <- renderTable({
    fits <- p2_fit()
    m_f  <- p2_metrics(fits$fwd, fits$s2_full)
    m_b  <- p2_metrics(fits$bwd, fits$s2_full)
    
    # R2 no ajustado directo desde summary()
    r2_f <- summary(fits$fwd)$r.squared
    r2_b <- summary(fits$bwd)$r.squared
    
    tibble::tibble(
      Metodo          = c("Forward", "Backward"),
      AIC             = c(m_f["AIC"],    m_b["AIC"]),
      BIC             = c(m_f["BIC"],    m_b["BIC"]),
      `R²`            = c(r2_f,          r2_b),          # <-- nuevo
      `R² ajustado`   = c(m_f["AdjR2"],  m_b["AdjR2"]),
      `Cp de Mallows` = c(m_f["Cp"],     m_b["Cp"]),
      PRESS           = c(m_f["PRESS"],  m_b["PRESS"])
    ) |>
      dplyr::mutate(
        AIC = round(AIC, 3),
        BIC = round(BIC, 3),
        `R²` = round(`R²`, 4),                          # <-- redondeo R²
        `R² ajustado` = round(`R² ajustado`, 4),
        `Cp de Mallows` = round(`Cp de Mallows`, 3),
        PRESS = round(PRESS, 1)
      )
  }, striped = TRUE, bordered = TRUE, digits = 3)
  
  
  # ValueBoxes adicionales
  output$p2_best_adjr2 <- renderValueBox({
    fits <- p2_fit()
    vals <- c(Forward = summary(fits$fwd)$adj.r.squared,
              Backward = summary(fits$bwd)$adj.r.squared)
    ganador <- names(which.max(vals))
    valueBox(ganador,
             subtitle = paste0("Mejor R² ajustado (", round(max(vals), 4), ")"),
             icon = icon("chart-line"), color = "purple")
  })
  
  output$p2_best_cp <- renderValueBox({
    fits <- p2_fit()
    cps <- c(Forward = p2_metrics(fits$fwd, fits$s2_full)["Cp"],
             Backward = p2_metrics(fits$bwd, fits$s2_full)["Cp"])
    ganador <- names(which.min(cps))
    valueBox(ganador,
             subtitle = paste0("Mejor (mín.) Cp (", round(min(cps), 3), ")"),
             icon = icon("bullseye"), color = "maroon")
  })
  
  output$p2_best_press <- renderValueBox({
    fits <- p2_fit()
    prs <- c(Forward = p2_metrics(fits$fwd, fits$s2_full)["PRESS"],
             Backward = p2_metrics(fits$bwd, fits$s2_full)["PRESS"])
    ganador <- names(which.min(prs))
    valueBox(ganador,
             subtitle = paste0("Mejor (mín.) PRESS (", round(min(prs), 1), ")"),
             icon = icon("gauge-high"), color = "navy")
  })
  
  # --- Summaries visibles en la UI 
  output$p2_sum_forward <- renderPrint({
    fits <- p2_fit()
    summary(fits$fwd)
  })
  
  output$p2_sum_backward <- renderPrint({
    fits <- p2_fit()
    summary(fits$bwd)
  })
  
  
  output$p2_obs_criterios <- renderUI({
    tags$div(
      class = "well well-sm", style = "margin-top:10px;",
      tags$strong("Interpretación — Criterios de selección (AIC, BIC, R² / R² ajustado, Cp, PRESS):"),
      tags$ul(
        tags$li("Los procedimientos Forward y Backward llegan al mismo modelo final (mismas métricas)."),
        tags$li(HTML("AIC ≈ <b>279.76</b> y BIC ≈ <b>290.46</b> en ambos: ninguno mejora al otro en el balance ajuste–complejidad.")),
        tags$li(HTML("R² ≈ <b>0.851</b> y R² ajustado ≈ <b>0.836</b>: el modelo explica ~<b>85%</b> de la variación del largo; ",
                     "el valor ajustado confirma un ajuste alto sin sobre-penalización por p.")),
        tags$li(HTML("Cp de Mallows ≈ <b>5.0</b> con <i>p</i> = 5 (intercepto + edad + 3 dummies de tanque): <b>Cp ≈ p</b> ⇒ ",
                     "modelo bien calibrado respecto al modelo completo.")),
        tags$li(HTML("PRESS ≈ <b>1469.9</b> (LOOCV) es idéntico en ambos métodos, señal de <b>igual desempeño predictivo</b> fuera de muestra."))
      ),
      tags$p(tags$em(
        "Conclusión: Forward y Backward convergen al mismo modelo lineal parsimonioso y con buen poder explicativo ",
        "(R²~0.85; R² ajustado~0.84). Se puede elegir cualquiera sin pérdida de rendimiento."
      ))
    )
  })
  
  
  output$p2_obs_modelo <- renderUI({
    tags$div(
      class = "well well-sm", style = "margin-top:10px;",
      tags$strong("Modelo seleccionado (Forward/Backward):"),
      tags$p(
        # Ecuación en notación simple (los 'temp' son dummies con Tanque 1 como referencia)
        tags$code("largo = 10.354  +  0.262·edad  +  1.064·temp2  +  1.869·temp3  −  7.363·temp4  +  ε")
      ),
      tags$p(
        "donde ",
        tags$code("temp2"), ", ", tags$code("temp3"), " y ", tags$code("temp4"),
        " son variables indicadoras (valen 1 si el pez está en el Tanque 2, 3 o 4, respectivamente; ",
        "y 0 en caso contrario). El Tanque 1 es la referencia."
      ),
      tags$strong("Lectura de los parámetros en el contexto:"),
      tags$ul(
        tags$li(tags$b("β0 = 10.354 (intercepto):"),
                " largo promedio estimado (en cm) para un pez del ", tags$b("Tanque 1"),
                " cuando la edad es 0 días. "),
        tags$li(tags$b("β1 = 0.262·edad:"),
                " por cada día adicional de edad, el largo esperado aumenta en ~", tags$b("0.26 cm"),
                " manteniendo fijo el tanque. "
                ),
        tags$li(tags$b("β2 = 1.064·temp2:"),
                " peces en ", tags$b("Tanque 2"),
                " son en promedio ~", tags$b("+1.06 cm"),
                " más largos que en Tanque 1, a misma edad; ",
                "sin embargo, este efecto no es significativo (p ≈ 0.65)."),
        tags$li(tags$b("β3 = 1.869·temp3:"),
                " peces en ", tags$b("Tanque 3"),
                " son ~", tags$b("+1.87 cm"),
                " más largos que en Tanque 1, a misma edad; ",
                "tampoco es significativo (p ≈ 0.42)."),
        tags$li(tags$b("β4 = −7.363·temp4:"),
                " peces en ", tags$b("Tanque 4"),
                " son en promedio ~", tags$b("7.36 cm más pequeños"),
                " que los del Tanque 1 a la misma edad; ",
                tags$b("este efecto es significativo"), " (p ≈ 0.003).")
      ),
      tags$strong("Esto quiere decir que: "),
      tags$ul(
        tags$li("La ", tags$b("edad"), " explica gran parte del tamaño de los peces (crecen ≈ 0.26 cm por día)."),
        tags$li("Los Tanques ", tags$b("2 y 3"), " no difieren claramente del Tanque 1 cuando se controla por edad."),
        tags$li(tags$b("Tanque 4"), " sí muestra peces consistentemente más pequeños a igual edad, ",
                "por ~7.4 cm en promedio. Esto sugiere revisar las condiciones de ese tanque ",
                "(temperatura, alimentación, densidad, etc.)."),
        tags$li("El error estándar residual (~5.39 cm) da la escala típica del error al predecir largos individuales.")
      ),
      tags$p(tags$em(
        "Resumen: La edad es la variable clave; el Tanque 4 está por debajo del resto incluso a misma edad. ",
  
      ))
    )
  })
  
  
  # Importante: estas líneas van DESPUÉS de crear los outputs
  outputOptions(output, "p2_sum_forward",  suspendWhenHidden = FALSE)
  outputOptions(output, "p2_sum_backward", suspendWhenHidden = FALSE)
  
  
  
  
  # --- Server: Pregunta 3 (agrega estos reactivos y outputs) ---
  p3_fit_bwd <- reactive({
    req(exists("datos"))
    mod_full <- lm(largo ~ edad + temp, data = datos)
    step(mod_full, direction = "backward", trace = 0)
  })
  
  output$p3_bp <- renderPrint({
    fit <- p3_fit_bwd()
    lmtest::bptest(fit)
  })
  
  output$p3_shapiro <- renderPrint({
    fit <- p3_fit_bwd()
    stdres <- rstandard(fit)
    shapiro.test(stdres)
  })
  
  output$p3_qq <- renderPlot({
    fit <- p3_fit_bwd()
    stdres <- rstandard(fit)
    ggplot(data.frame(stdres = stdres), aes(sample = stdres)) +
      stat_qq() + stat_qq_line() +
      labs(title = "QQ-plot residuos estandarizados (modelo lineal)") +
      theme_minimal()
  })
  
  # VIF con nombres y ajuste para factores 
  output$p3_vif <- renderTable({
    fit <- p3_fit_bwd()
    v <- car::vif(fit)
    
    if (is.matrix(v)) {
      # Caso con factores: car::vif devuelve GVIF y Df
      df <- as.data.frame(v)
      df$Variable <- rownames(df)
      
      # Si están GVIF y Df, calculamos el VIF ajustado recomendado por Fox:
      if (all(c("GVIF", "Df") %in% colnames(df))) {
        df$`VIF (ajustado)` <- df$GVIF^(1/(2*df$Df))
        out <- df[, c("Variable", "Df", "GVIF", "VIF (ajustado)")]
      } else {
        # Raro, pero por si cambia el formato
        out <- df
        out$Variable <- rownames(df)
        out <- out[, c("Variable", setdiff(colnames(out), "Variable"))]
      }
    } else {
      # Caso simple: vector con nombres
      out <- tibble::tibble(
        Variable = names(v),
        VIF = as.numeric(v)
      )
    }
    
    # Redondeo 
    out |> dplyr::mutate(dplyr::across(where(is.numeric), ~round(.x, 3)))
  },
  striped = TRUE, bordered = TRUE, digits = 3)
  
  
  
  # Residuos vs Ajustados
  output$p3_resfit <- renderPlot({
    fit <- p3_fit_bwd()
    df  <- data.frame(fitted = fitted(fit), stdres = rstandard(fit))
    ggplot(df, aes(x = fitted, y = stdres)) +
      geom_point(alpha = 0.7) +
      geom_hline(yintercept = 0, linetype = 2) +
      geom_smooth(method = "loess", se = FALSE) +
      labs(x = "Ajustados", y = "Residuos estandarizados",
           title = "Residuos vs Ajustados") +
      theme_minimal()
  })
  
  # Scale–Location
  output$p3_scaleloc <- renderPlot({
    fit <- p3_fit_bwd()
    df  <- data.frame(fitted = fitted(fit), absstd = sqrt(abs(rstandard(fit))))
    ggplot(df, aes(x = fitted, y = absstd)) +
      geom_point(alpha = 0.7) +
      geom_smooth(method = "loess", se = FALSE) +
      labs(x = "Ajustados", y = "√|Residuos estandarizados|",
           title = "Scale–Location") +
      theme_minimal()
  })
  
  # Outliers 

  # --- Helper: detector bivariado (edad, largo) con χ² df=2 ---
  identificar_outliers_bivariados <- function(df, x_col, y_col, alpha = 0.05, robust = FALSE) {
    stopifnot(x_col %in% names(df), y_col %in% names(df))
    xy <- df[, c(x_col, y_col)]
    xy <- stats::na.omit(xy)
    idx_validos <- as.integer(rownames(xy))
    
    if (!robust) {
      mu <- colMeans(xy)
      S  <- stats::cov(xy)
    } else {
      if (!requireNamespace("robustbase", quietly = TRUE)) {
        stop("Para robust=TRUE necesitas 'robustbase'.")
      }
      mcd <- robustbase::covMcd(xy)
      mu  <- mcd$center
      S   <- mcd$cov
    }
    
    d2   <- stats::mahalanobis(xy, center = mu, cov = S)
    thr  <- stats::qchisq(1 - alpha, df = 2)
    flag <- d2 > thr
    
    list(
      indices_outliers = idx_validos[flag],
      umbral = thr,
      resumen = tibble::tibble(
        id   = idx_validos,
        x    = xy[[x_col]],
        y    = xy[[y_col]],
        D2   = as.numeric(d2),
        flag = flag
      )
    )
  }
  
  # --- RESET (linealidad/especificación) ---
  output$p3_reset <- renderPrint({
    mod <- p3_fit_bwd()
    # Potencias de valores ajustados (2 y 3) es lo clásico
    lmtest::resettest(mod, power = 2:3, type = "fitted")
  })
  
  # --- Durbin–Watson (independencia) ---
  output$p3_dw <- renderPrint({
    lmtest::dwtest(p3_fit_bwd())
  })
  
  # --- Media cero de residuos ---
  output$p3_media_cero <- renderUI({
    res <- test_media_cero(p3_fit_bwd())
    if (res$tipo == "intercepto") {
      tags$div(
        class = "well well-sm",
        tags$h4("Media cero de los residuos"),
        tags$ul(
          tags$li(tags$b("H₀:"), " E(e) = 0; ",
                  tags$b("H₁:"), " E(e) ≠ 0."),
          tags$li("Con intercepto en el modelo, ", tags$code("∑eᵢ = 0"),
                  " por construcción; el test no es informativo.")
        ),
        tags$p(HTML(sprintf("n = %d; media de e = %.4f; suma(e) = %.2e.",
                            res$n, res$media, res$suma)))
      )
    } else {
      tags$div(
        class = "well well-sm",
        tags$h4("Media cero de los residuos"),
        tags$ul(
          tags$li(tags$b("H₀:"), " E(e) = 0; ",
                  tags$b("H₁:"), " E(e) ≠ 0.")
        ),
        tags$p(HTML(sprintf("t = %.3f, p-valor = %.4g; n = %d; media de e = %.4f.",
                            res$t, res$p, res$n, res$media))),
        tags$p(if (res$p < 0.05) HTML("<b>Se rechaza H₀</b>: evidencia de media no nula.")
               else HTML("<b>No se rechaza H₀</b>: compatible con media cero."))
      )
    }
  })
  
  
  # --- Reactivo P3: resultado bivariado edad–largo ---
  p3_out_biv <- reactive({
    identificar_outliers_bivariados(datos, "edad", "largo", alpha = 0.05, robust = FALSE)
  })
  
  # --- Gráfico P3: puntos + outliers etiquetados ---
  output$p3_maha_biv_plot <- renderPlot({
    res <- p3_out_biv()
    
    ggplot(datos, aes(x = edad, y = largo)) +
      geom_point(alpha = 0.75, color = "grey40") +
      # remarcar outliers (si hay)
      geom_point(data = dplyr::filter(res$resumen, flag),
                 aes(x = x, y = y), color = "#d62728", size = 2.8) +
      ggrepel::geom_text_repel(
        data = dplyr::filter(res$resumen, flag),
        aes(x = x, y = y, label = id), size = 3, color = "#d62728"
      ) +
      labs(
        title = "Outliers bivariados por distancia de Mahalanobis",
        subtitle = paste0("Umbral χ²(df=2, 0.95) = ", round(res$umbral, 2)),
        x = "Edad (días)", y = "Largo (cm)"
      ) +
      theme_minimal()
  })
  
  # ------------------ P4 · Vistas alternativas de influencia -------------------
  p4_fit_bwd <- reactive({
    req(is.data.frame(datos), nrow(datos) > 0)   # <-- esta línea NO cierra el bloque
    mod_full <- lm(largo ~ edad + temp, data = datos)
    step(mod_full, direction = "backward", trace = 0)
  })
    
  
  # Calcula todas las métricas y umbrales estándar
  p4_influence <- reactive({
    fit <- p4_fit_bwd()
    n   <- stats::nobs(fit)
    p   <- length(coef(fit))           # incluye el intercepto
    
    cook    <- cooks.distance(fit)
    dfits_v <- dffits(fit)
    covr    <- covratio(fit)
    dfb_mat <- dfbetas(fit)            # matriz n x p (por coeficiente)
    
    thr_cook  <- 4/(n - p - 1)         # (diapositiva)
    thr_dfits <- 2*sqrt(p/n)           # regla usual
    thr_covr  <- 3*p/n                 # |COVRATIO-1| > 3p/n
    thr_dfb   <- 2/sqrt(n)             # por coeficiente
    
    infl_cook  <- cook > thr_cook
    infl_dfits <- abs(dfits_v) > thr_dfits
    infl_covr  <- abs(covr - 1) > thr_covr
    infl_dfb   <- apply(abs(dfb_mat) > thr_dfb, 1, any)  # al menos un coef excede
    
    tibble::tibble(
      id        = seq_len(n),
      cook      = as.numeric(cook),
      dfits     = as.numeric(dfits_v),
      covratio  = as.numeric(covr),
      dfb_hits  = rowSums(abs(dfb_mat) > thr_dfb),  # cuántos coef superan el corte
      flag_cook = infl_cook,
      flag_dfits= infl_dfits,
      flag_covr = infl_covr,
      flag_dfb  = infl_dfb,
      thr_cook  = thr_cook,
      thr_dfits = thr_dfits,
      thr_covr  = thr_covr,
      thr_dfb   = thr_dfb
    )
  })
  
  
  

  # --- Cook ---------------------------------------------------------------------
  output$p4_cook_rank <- renderPlot({
    dg  <- p4_influence() |>
      dplyr::arrange(dplyr::desc(cook)) |>
      dplyr::mutate(id_f = factor(id, levels = id))
    thr <- unique(dg$thr_cook)[1]
    labs_df <- dplyr::filter(dg, flag_cook)
    
    g <- ggplot(dg, aes(x = id_f, y = cook, color = flag_cook)) +
      geom_segment(aes(xend = id_f, y = 0, yend = cook), linewidth = 0.6, alpha = .85) +
      geom_point(size = 2.3) +
      geom_hline(yintercept = thr, linetype = 2) +
      scale_color_manual(values = c("FALSE" = "grey65", "TRUE" = "#d62728")) +
      labs(title = "Cook — ranking (mayor a menor)",
           subtitle = paste0("Umbral 4/(n − p − 1) = ", round(thr, 4)),
           x = "Observaciones (ordenadas)", y = "Cook's D", color = "Supera umbral") +
      theme_minimal() + theme(axis.text.x = element_blank())
    
    if (nrow(labs_df) > 0) {
      g <- g + ggrepel::geom_text_repel(
        data = labs_df, aes(label = id),
        size = 3.2, max.overlaps = Inf, segment.color = NA
      )
    }
    g
  })
  
  # Largo vs Edad con líneas por tanque e influyentes 
  output$p4_plot_scatter <- renderPlot({
    inf <- p4_influence()                                # usa nuevo reactivo
    dat_flag <- dplyr::bind_cols(datos, inf)             # junta por filas (mismo orden)
    
    thr <- unique(dat_flag$thr_cook)[1]
    
    ggplot(dat_flag, aes(x = edad, y = largo, color = temp)) +
      geom_point(alpha = 0.75) +
      # líneas por grupo (un lm por tanque)
      geom_smooth(method = "lm", se = FALSE, linewidth = 1) +
      # resaltar influyentes por Cook
      geom_point(data = dplyr::filter(dat_flag, flag_cook),
                 shape = 21, stroke = 1.2, fill = NA, size = 3, color = "black") +
      ggrepel::geom_text_repel(
        data = dplyr::filter(dat_flag, flag_cook),
        aes(label = id), color = "black", size = 3, max.overlaps = Inf
      ) +
      scale_color_brewer(palette = "Set2") +
      labs(
        title = "Largo vs Edad — puntos influyentes (Cook)",
        subtitle = paste0("Se resaltan observaciones con Cook's D > 4/(n − p − 1) = ",
                          round(thr, 4)),
        x = "Edad (días)", y = "Largo (cm)", color = "Tanque"
      ) +
      theme_minimal()
  })
  
  # --- COVRATIO -----------------------------------------------------------------
  output$p4_covratio_rank <- renderPlot({
    dg  <- p4_influence() |>
      dplyr::mutate(dist = abs(covratio - 1)) |>
      dplyr::arrange(dplyr::desc(dist)) |>
      dplyr::mutate(id_f = factor(id, levels = id))
    thr <- unique(dg$thr_covr)[1]
    labs_df <- dplyr::filter(dg, flag_covr)
    
    g <- ggplot(dg, aes(x = id_f, y = dist, color = flag_covr)) +
      geom_segment(aes(xend = id_f, y = 0, yend = dist), linewidth = 0.6, alpha = .85) +
      geom_point(size = 2.3) +
      geom_hline(yintercept = thr, linetype = 2) +
      scale_color_manual(values = c("FALSE" = "grey65", "TRUE" = "#1f77b4")) +
      labs(title = "COVRATIO — distancia a 1 (|COVRATIO−1|)",
           subtitle = paste0("Umbral 3p/n = ", round(thr, 4)),
           x = "Observaciones (ordenadas)", y = "|COVRATIO−1|", color = "Supera umbral") +
      theme_minimal() + theme(axis.text.x = element_blank())
    
    if (nrow(labs_df) > 0) {
      g <- g + ggrepel::geom_text_repel(
        data = labs_df, aes(label = id),
        size = 3.2, max.overlaps = Inf, segment.color = NA
      )
    }
    g
  })
  
  # ---------- DFITS (sin ggrepel para evitar el viewport 0) ----------
  output$p4_dfits_rank <- renderPlot({
    dg  <- p4_influence() |>
      dplyr::mutate(abs_dfits = abs(dfits)) |>
      dplyr::arrange(dplyr::desc(abs_dfits)) |>
      dplyr::mutate(id_f = factor(id, levels = id))
    thr <- unique(dg$thr_dfits)[1]
    labs_df <- dplyr::filter(dg, flag_dfits)
    
    g <- ggplot(dg, aes(x = id_f, y = abs_dfits, color = flag_dfits)) +
      geom_segment(aes(xend = id_f, y = 0, yend = abs_dfits), linewidth = 0.6, alpha = .85) +
      geom_point(size = 2.3) +
      geom_hline(yintercept = thr, linetype = 2) +
      scale_color_manual(values = c("FALSE" = "grey65", "TRUE" = "#9467bd")) +
      labs(title = "DFITS — ranking por |DFITS|",
           subtitle = paste0("Umbral 2√(p/n) = ", round(thr, 4)),
           x = "Observaciones (ordenadas)", y = "|DFITS|", color = "Supera umbral") +
      theme_minimal() + theme(axis.text.x = element_blank())
    
    if (nrow(labs_df) > 0) {
      g <- g + geom_text(
        data = labs_df, aes(label = id),
        vjust = -0.6, size = 3.2, show.legend = FALSE, check_overlap = TRUE
      )
    }
    g
  })
  
  # ---------- DFBETAS 
  output$p4_dfb_rank <- renderPlot({
    inf <- p4_influence() |>
      dplyr::arrange(dplyr::desc(dfb_hits)) |>
      dplyr::mutate(id_f = factor(id, levels = id))
    thr <- unique(inf$thr_dfb)[1]
    labs_df <- dplyr::filter(inf, flag_dfb)
    
    g <- ggplot(inf, aes(x = id_f, y = dfb_hits, color = flag_dfb)) +
      geom_segment(aes(xend = id_f, y = 0, yend = dfb_hits), linewidth = 0.6, alpha = .85) +
      geom_point(size = 2.3) +
      scale_color_manual(values = c("FALSE" = "grey65", "TRUE" = "#e15759")) +
      labs(title = "DFBETAS — Nº de coeficientes sobre el corte (2/√n)",
           subtitle = paste0("Corte |DFBETA| > ", round(thr, 4)),
           x = "Observaciones (ordenadas)", y = "Nº de coeficientes > 2/√n", color = "Tiene alguno > corte") +
      theme_minimal() + theme(axis.text.x = element_blank())
    
    if (nrow(labs_df) > 0) {
      g <- g + geom_text(
        data = labs_df, aes(label = id),
        vjust = -0.6, size = 3.2, show.legend = FALSE, check_overlap = TRUE
      )
    }
    g
  })
  
  output$p4_interpretacion <- renderUI({
    HTML('
  <div style="margin-top:14px">
    <h4>Interpretación — P4: puntos influyentes</h4>

      <li><b>Distancia de Cook (ranking y dispersión Largo–Edad):</b> se identifican como más influyentes las obs. <b>12</b>, <b>23</b> y <b>44</b> (superan el umbral 4/(n−p−1)). Estas son las que, al quitarlas, más cambian los valores ajustados del modelo. En el diagrama Largo–Edad quedan marcadas y se aprecia que están en zonas que pueden “tirar” la recta/curva de ajuste.</li>
      <li><b>DFITS (ranking por |DFITS|):</b> resalta principalmente <b>2</b>, <b>14</b> y <b>23</b>. DFITS mide cuánto cambia el valor ajustado de cada observación si esa misma observación se deja fuera; es una señal útil, pero suele ser más “sensitiva” y puede marcar puntos que no cambian el ajuste global tanto como Cook.</li>
      <li><b>COVRATIO (distancia a 1):</b> ninguna observación supera el umbral |COVRATIO−1| &gt; 3p/n, lo que sugiere que la matriz de varianzas–covarianzas de los parámetros no se desestabiliza fuertemente por puntos individuales.</li>
      <li><b>DFBETAS (n.º de coeficientes sobre el corte 2/√n):</b> algunas observaciones (p. ej., <b>1</b>, <b>2</b>, <b>17</b>, <b>43</b>) afectan uno o varios coeficientes en particular; es útil cuando el interés es saber qué parámetro cambia, pero no necesariamente indica el mayor impacto en predicciones globales.</li>
    </ul>

    <p><b>En resumen: Si una observación es “influyente”, significa que <i>empuja</i> el resultado del modelo más de lo normal. En estos datos (largo de peces según edad y tanque), las obs. <b>12</b>, <b>23</b> y <b>44</b> son las que más cambian el modelo completo al retirarlas, por lo que conviene revisarlas primero (errores de registro, condiciones de medición, etc.).</p></b>

    <b>Nota metodológica:</b> Para destacar en el diagrama final se usa <b>Cook</b> porque es un indicador <i>global</i> del impacto de cada observación (combina cambio en predicciones y en el leverage). ", "DFITS, COVRATIO y DFBETAS aportan diagnósticos <i>parciales</i> (predicción, precisión o parámetros), ", "pero Cook condensa la evidencia y es el estándar recomendado para señalar los puntos a revisar primero. "
    Ademas de que aquí interesa que las <u>predicciones de largo</u> (según edad y tanque) sean estables. La <b>Distancia de Cook</b> resume en una sola medida el efecto conjunto de <i>residuo</i> (qué tan fuera de línea está el punto) y <i>palanca</i> (qué tan extremo es en las variables explicativas), cuantificando <u>cuánto cambia el ajuste global</u> si quitamos esa observación. </li> "(e.g., Kutner et al., <i>Applied Linear Regression Models</i>)."
      

    <p><b>Conclusión:</b> dado el objetivo predictivo y la necesidad de un criterio global, <b>se prioriza Distancia de Cook</b>. Con ello, <b>12</b>, <b>23</b> y <b>44</b> son las candidatas a revisión (ver consistencia de la edad, asignación de tanque, unidades de medida del largo, etc.). No se elimina ninguna automáticamente: primero se verifica si hay error de registro o si representan casos reales (por ejemplo, peces muy viejos/jóvenes en un tanque atípico). Si son válidos, el modelo debe <i>explicarlos</i> (p. ej., permitiendo curvatura o interacciones); si son errores, corresponde corregirlos o excluirlos con respaldo.</p>
  </div>')
  })
  
  
  
  output$p5_text <- renderUI({
    tagList(
      HTML('
      <div style="font-size:15.5px; line-height:1.5">
        <h4 style="margin-top:0">P5 · Comparación de modelos y modelo cuadrático</h4>

        <h5>1) ¿Qué modelo explica mejor?</h5>
        <ul>
          <li><b>Modelo cuadrático</b> (largo ~ edad + edad² + temp) &gt; modelo lineal (largo ~ edad + temp):
              AIC <b>222.3</b> vs 279.8, BIC <b>234.8</b> vs 290.5, R² ajustado <b>0.956</b> vs 0.836, PRESS <b>404.9</b> vs 1469.9.
              Conclusión: <b>ajusta mejor y predice mejor</b>; el efecto de edad no es puramente lineal.</li>
        </ul>

        <h5>2) Modelo seleccionado (cuadrático) — fórmula explícita</h5>
        <p>Referencia: <code>temp1</code>. Indicadores: <code>I(temp=2)</code>, <code>I(temp=3)</code>, <code>I(temp=4)</code>.</p>
    '),
      
      # Ecuación del modelo (una sola línea)
      mj('\\hat{\\text{largo}} = -2.5416\\; +\\; 0.69045\\,\\text{edad}\\; -\\; 0.0025642\\,\\text{edad}^{2}\\; +\\; 1.0636\\,\\mathbb{I}(\\text{temp}=2)\\; +\\; 1.8691\\,\\mathbb{I}(\\text{temp}=3)\\; -\\; 7.3628\\,\\mathbb{I}(\\text{temp}=4)'),
      
      HTML('
        <p style="margin-top:10px"><small>Nota: \\(\\mathbb{I}(\\cdot)\\) vale 1 si la condición es verdadera y 0 en caso contrario.</small></p>

        <h5>3) ¿Qué significan los coeficientes en el contexto?</h5>
        <ul>
          <li><b>Intercepto</b> (−2.5416): valor de anclaje del ajuste cuando edad=0 y tanque=1 (no tiene lectura práctica directa, solo posiciona la curva).</li>
          <li><b>Edad</b> (+0.69045) y <b>Edad²</b> (−0.0025642): juntos forman una <b>curvatura cóncava</b>. 
              Al inicio el largo <b>aumenta rápido</b> con la edad; luego el incremento <b>se desacelera</b>.</li>
        </ul>
    '),
      
      # Vértice (edad donde cambia el ritmo de crecimiento marginal)
      mj('\\text{Edad de vértice:}\\; \\text{edad}^{*} = -\\frac{b_{1}}{2b_{2}} = -\\frac{0.69045}{2(-0.0025642)} \\approx 135\\;\\text{días}'),
      
      HTML('
        <ul>
          <li><b>Tanques (vs. tanque 1)</b>:
            <ul>
              <li><b>temp2 = +1.0636 cm</b> (no significativo): ligeramente mayor, sin evidencia concluyente.</li>
              <li><b>temp3 = +1.8691 cm</b> (no significativo): también mayor, sin evidencia concluyente.</li>
              <li><b>temp4 = −7.3628 cm</b> (<b>muy significativo</b>): peces ~7.4 cm <b>más cortos</b>, controlando por edad → sugiere <b>condiciones menos favorables</b> en tanque 4.</li>
            </ul>
          </li>
        </ul>

        <h5>4) Conclusión </h5>
        <ul>
          <li>Usar el <b>modelo cuadrático</b> para describir y predecir el largo por edad y tanque.</li>
          <li>El efecto de edad es <b>no lineal</b> (crece y se desacelera); revisar <b>tanque 4</b> por desempeño consistentemente menor.</li>
        </ul>

        <p style="color:#555; font-size:13.5px">
          (Del ajuste cuadrático: R² ajustado = 0.956; AIC = 222.3; BIC = 234.8; PRESS = 404.9)
        </p>
      </div>
    ')
    )
  })
  
  
  
  

  
  
  
  # --- Server: Pregunta 5 (añade AdjR2, Cp, PRESS) ---
  
  
  p5_models <- reactive({
    req(exists("datos"))
    
    # Lineal: full (edad + temp) y backward
    mod_full_lin <- lm(largo ~ edad + temp, data = datos)
    mod_bwd      <- step(mod_full_lin, direction = "backward", trace = 0)
    
    # Cuadrático: full (edad + edad^2 + temp)
    mod_quad_full <- lm(largo ~ edad + I(edad^2) + temp, data = datos)
    
    list(
      bwd          = mod_bwd,
      quad         = mod_quad_full,
      s2_full_lin  = summary(mod_full_lin)$sigma^2,     # Cp para modelos lineales
      s2_full_quad = summary(mod_quad_full)$sigma^2     # Cp para modelos cuadráticos
    )
  })
  
  # Helper de métricas
  p5_metrics <- function(mod, s2_full) {
    n     <- stats::nobs(mod)
    p     <- length(coef(mod))                  # incluye intercepto
    rss   <- sum(residuals(mod)^2)
    r2    <- summary(mod)$r.squared
    adjr2 <- summary(mod)$adj.r.squared
    h     <- hatvalues(mod)
    press <- sum((residuals(mod)/(1 - h))^2)
    cp    <- rss / s2_full - (n - 2*p)
    
    c(AIC = AIC(mod), BIC = BIC(mod),
      R2 = r2, AdjR2 = adjr2,
      Cp = cp, PRESS = press)
  }
  
  output$p5_tab_criterios <- renderTable({
    ms  <- p5_models()
    
    # Cp del lineal respecto a su full lineal; Cp del cuadrático respecto a su full cuadrático
    m_b <- p5_metrics(ms$bwd,  ms$s2_full_lin)
    m_q <- p5_metrics(ms$quad, ms$s2_full_quad)
    
    tibble::tibble(
      Modelo            = c("Lineal (backward)", "Cuadrático (edad + edad^2 + temp)"),
      AIC               = c(m_b["AIC"],    m_q["AIC"]),
      BIC               = c(m_b["BIC"],    m_q["BIC"]),
      `R²`              = c(m_b["R2"],     m_q["R2"]),
      `R² ajustado`     = c(m_b["AdjR2"],  m_q["AdjR2"]),
      `Cp de Mallows`   = c(m_b["Cp"],     m_q["Cp"]),
      PRESS             = c(m_b["PRESS"],  m_q["PRESS"])
    ) |>
      dplyr::mutate(
        AIC = round(AIC, 3), BIC = round(BIC, 3),
        `R²` = round(`R²`, 4), `R² ajustado` = round(`R² ajustado`, 4),
        `Cp de Mallows` = round(`Cp de Mallows`, 3),
        PRESS = round(PRESS, 1)
      )
  }, striped = TRUE, bordered = TRUE, digits = 3)
  
  
  # Nuevos valueBoxes
  output$p5_best_adjr2 <- renderValueBox({
    ms <- p5_models()
    vals <- c(Lineal = summary(ms$bwd)$adj.r.squared,
              Cuadratico = summary(ms$quad)$adj.r.squared)
    ganador <- names(which.max(vals))
    valueBox(ganador,
             subtitle = paste0("Mejor R² ajustado (", round(max(vals), 4), ")"),
             icon = icon("chart-line"), color = "purple")
  })
  
  output$p5_best_cp <- renderValueBox({
    ms <- p5_models()
    cps <- c(Lineal = p5_metrics(ms$bwd, ms$s2_full)["Cp"],
             Cuadratico = p5_metrics(ms$quad, ms$s2_full)["Cp"])
    ganador <- names(which.min(cps))
    valueBox(ganador,
             subtitle = paste0("Mejor (mín.) Cp (", round(min(cps), 3), ")"),
             icon = icon("bullseye"), color = "maroon")
  })
  
  output$p5_best_press <- renderValueBox({
    ms <- p5_models()
    prs <- c(Lineal = p5_metrics(ms$bwd, ms$s2_full)["PRESS"],
             Cuadratico = p5_metrics(ms$quad, ms$s2_full)["PRESS"])
    ganador <- names(which.min(prs))
    valueBox(ganador,
             subtitle = paste0("Mejor (mín.) PRESS (", round(min(prs), 1), ")"),
             icon = icon("gauge-high"), color = "navy")
  })
  
  
  output$p5_best_aic <- renderValueBox({
    ms <- p5_models()
    aics <- c(Lineal = AIC(ms$bwd), Cuadratico = AIC(ms$quad))
    valueBox(
      value = names(which.min(aics)),
      subtitle = paste0("Mejor por AIC (", round(min(aics), 2), ")"),
      icon = icon("trophy"), color = "teal"
    )
  })
  
  output$p5_best_bic <- renderValueBox({
    ms <- p5_models()
    bics <- c(Lineal = BIC(ms$bwd), Cuadratico = BIC(ms$quad))
    valueBox(
      value = names(which.min(bics)),
      subtitle = paste0("Mejor por BIC (", round(min(bics), 2), ")"),
      icon = icon("award"), color = "olive"
    )
  })
  
  output$p5_sum_bwd <- renderText({
    ms <- p5_models()
    paste(capture.output(summary(ms$bwd)), collapse = "\n")
  })
  
  output$p5_sum_quad <- renderText({
    ms <- p5_models()
    paste(capture.output(summary(ms$quad)), collapse = "\n")
  })
  
  
  output$p5_obs_criterios <- renderUI({
    tags$div(
      class = "well well-sm", style = "margin-top:10px;",
      tags$strong("Interpretación — Comparación de modelos (AIC, BIC, R², R² ajustado, Cp, PRESS):"),
      tags$ul(
        tags$li(tags$b("El modelo cuadrático (edad + edad² + temp) domina al lineal."),
                " Presenta AIC menor (222.3 vs 279.8) y BIC menor (234.8 vs 290.5),",
                " por lo que logra mejor equilibrio entre ajuste y complejidad."),
        tags$li(tags$b("Capacidad explicativa:"),
                " R² = 0.961 y R² ajustado = 0.956 en el cuadrático, frente a 0.851 y 0.836 en el lineal.",
                " Es decir, el cuadrático explica ~", tags$b("96%"), " de la variabilidad del largo,",
                " mientras el lineal explica ~", tags$b("85%"), "."),
        tags$li(tags$b("Error de predicción (LOOCV – PRESS):"),
                " el cuadrático obtiene ", tags$b("404.9"), " vs ", tags$b("1469.9"),
                " del lineal; sustancialmente mejor desempeño fuera de muestra."),
        tags$li(tags$b("Consistencia del tamaño del modelo (Cp de Mallows):"),
                " Cp≈p en ambos (lineal: Cp≈5 con p=5; cuadrático: Cp≈6 con p=6),",
                " lo que sugiere que, dentro de cada familia, no faltan ni sobran términos relevantes."),
        tags$li("En términos sustantivos, el cuadrático captura la ", tags$b("curvatura"),
                " de la relación entre edad y largo; el lineal solo permite un crecimiento constante.")
      ),
    )
  })
  
  output$p5_obs_modelo <- renderUI({
    tags$div(
      class = "well well-sm", style = "margin-top:10px;",
      tags$strong("Modelo seleccionado (Cuadrático):"),
      tags$p(
        
        tags$code(
          "largo = -2.542  +  0.690·edad  −  0.002564·edad^2  +  1.064·temp2  +  1.869·temp3  −  7.363·temp4  +  ε"
        )
      ),
      tags$p(
        "donde ",
        tags$code("temp2"), ", ", tags$code("temp3"), " y ", tags$code("temp4"),
        " son variables indicadoras (valen 1 si el pez está en el Tanque 2, 3 o 4, respectivamente; ",
        "y 0 en caso contrario). El Tanque 1 es la referencia."
      ),
      
      tags$strong("Lectura de los parámetros en el contexto:"),
      tags$ul(
        tags$li(
          tags$b("β0 = −2.542 (intercepto): "),
          "valor de anclaje del ajuste cuando edad = 0 y tanque = 1. ",
          "No tiene lectura biológica directa (edad 0 no está en el rango de interés), ",
          "pero sirve para ubicar la curva."
        ),
        tags$li(
          tags$b("β1 = 0.690·edad (efecto lineal de la edad): "),
          "al aumentar la edad, el largo medio aumenta. Este término gobierna el ",
          tags$b("crecimiento inicial rápido")
        ),
        tags$li(
          tags$b("β2 = −0.002564·edad^2 (curvatura): "),
          "hace que el efecto de la edad sea ",
          tags$b("cóncavo (desaceleración)"),
          ". Es decir, los peces siguen creciendo con la edad, pero ",
          "cada día adicional aporta un aumento menor que el anterior."
        ),
        tags$li(
          
          HTML(
            paste0(
              "<b>Edad de vértice</b> (pico del crecimiento marginal): ",
              "<code>edad* = -β1/(2·β2) ≈ -0.690/(2·(-0.002564)) ≈ 135 días</code>. ",
              "A partir de ~135 días, el incremento por día comienza a disminuir más notoriamente."
            )
          )
        ),
        tags$li(
          tags$b("β(temp2) = +1.064 cm (Tanque 2 vs 1): "),
          "ligeramente mayor, ",
          tags$i("sin evidencia concluyente"),
          " (no significativo)."
        ),
        tags$li(
          tags$b("β(temp3) = +1.869 cm (Tanque 3 vs 1): "),
          "también mayor, ",
          tags$i("sin evidencia concluyente"),
          " (no significativo)."
        ),
        tags$li(
          tags$b("β(temp4) = −7.363 cm (Tanque 4 vs 1): "),
          "peces en el Tanque 4 son en promedio ",
          tags$b("~7.36 cm más cortos"),
          " que en el Tanque 1 a misma edad; ",
          tags$b("efecto significativo")
          ,"."
        )
      ),
      
      tags$strong("Se elige el modelo cuadrático y no el lineal, esto porque tiene:"),
      tags$ul(
        tags$li("Mejores métricas: AIC = ", tags$b("222.3"), " vs 279.8; BIC = ", tags$b("234.8"),
                " vs 290.5; R² ajustado = ", tags$b("0.956"), " vs 0.836; PRESS = ",
                tags$b("404.9"), " vs 1469.9. "),
        tags$li("Estas mejoras indican que el modelo cuadrático ",
                tags$b("ajusta y predice mejor"),
                " y captura la ",
                tags$b("desaceleración natural del crecimiento"),
                " con la edad.")
      ),
      
      tags$strong("Esto quiere decir que:"),
      tags$ul(
        tags$li("El largo crece con la edad, pero el ritmo es mayor al inicio y luego se desacelera (curva cóncava)."),
        tags$li("El Tanque 4 muestra longitudes consistentemente menores a igual edad → ",
                tags$b("revisar condiciones operativas"),
                " (temperatura efectiva, densidad, alimentación, etc.)."),
        tags$li("El modelo es adecuado para describir y predecir largo por edad y tanque dentro del rango observado.")
      ),
      tags$p(
        tags$em(
          "Resumen: el efecto de la edad no es lineal; el modelo cuadrático capta mejor la dinámica de crecimiento y ",
          "permite decisiones más finas. Priorizar mejoras en Tanque 4."
        )
      )
    )
  })
  
  
  
  
  # --- Server: Pregunta 6 
  p6_mod_quad <- reactive({
    req(exists("datos"))
    lm(largo ~ edad + I(edad^2) + temp, data = datos)
  })
  
  output$p6_shapiro <- renderPrint({
    fit <- p6_mod_quad()
    stdres <- rstandard(fit)
    shapiro.test(stdres)
  })
  
  output$p6_bp <- renderPrint({
    fit <- p6_mod_quad()
    lmtest::bptest(fit)
  })
  
  output$p6_qq <- renderPlot({
    fit <- p6_mod_quad()
    stdres <- rstandard(fit)
    ggplot(data.frame(stdres = stdres), aes(sample = stdres)) +
      stat_qq() + stat_qq_line() +
      labs(title = "QQ-plot residuos estandarizados (modelo cuadrático)") +
      theme_minimal()
  })
  
  # --- P6 · VIF con nombres y ajuste para factores (GVIF -> VIF ajustado) ---
output$p6_vif <- renderTable({
  fit <- p6_mod_quad()              
  vif_obj <- car::vif(fit)

  if (is.matrix(vif_obj)) {
    # Caso con factores (car::vif devuelve GVIF y Df)
    df   <- vif_obj[, "Df"]
    gvif <- vif_obj[, "GVIF"]
    vif_adj <- gvif^(1 / (2 * df))  

    dplyr::tibble(
      Variable       = rownames(vif_obj),
      Df             = as.numeric(df),
      GVIF           = round(as.numeric(gvif), 3),
      `VIF (ajustado)` = round(as.numeric(vif_adj), 3)
    )
  } else {
    # Caso simple: todas las variables con 1 df (car::vif devuelve vector nombrado)
    dplyr::tibble(
      Variable = names(vif_obj),
      VIF      = round(as.numeric(vif_obj), 3)
    )
  }
}, striped = TRUE, bordered = TRUE, digits = 3)

  
  # --- P6: Residuos vs Ajustados (modelo cuadrático) ---
  output$p6_resfit <- renderPlot({
    fit <- p6_mod_quad()
    df  <- data.frame(fitted = fitted(fit), stdres = rstandard(fit))
    ggplot(df, aes(x = fitted, y = stdres)) +
      geom_point(alpha = 0.7) +
      geom_hline(yintercept = 0, linetype = 2) +
      geom_smooth(method = "loess", se = FALSE) +
      labs(x = "Ajustados", y = "Residuos estandarizados",
           title = "Residuos vs Ajustados (cuadrático)") +
      theme_minimal()
  })
  
  # --- P6: Scale–Location (modelo cuadrático) ---
  output$p6_scaleloc <- renderPlot({
    fit <- p6_mod_quad()
    df  <- data.frame(fitted = fitted(fit), absstd = sqrt(abs(rstandard(fit))))
    ggplot(df, aes(x = fitted, y = absstd)) +
      geom_point(alpha = 0.7) +
      geom_smooth(method = "loess", se = FALSE) +
      labs(x = "Ajustados", y = "√|Residuos estandarizados|",
           title = "Scale–Location (cuadrático)") +
      theme_minimal()
  })
  
  # --- RESET (linealidad/especificación) ---
  output$p6_reset <- renderPrint({
    mod <- p6_mod_quad()
    lmtest::resettest(mod, power = 2:3, type = "fitted")
  })
  
  # --- Durbin–Watson (independencia) ---
  output$p6_dw <- renderPrint({
    lmtest::dwtest(p6_mod_quad())
  })
  
  # --- Media cero de residuos ---
  output$p6_media_cero <- renderUI({
    res <- test_media_cero(p6_mod_quad())
    if (res$tipo == "intercepto") {
      tags$div(
        class = "well well-sm",
        tags$h4("Media cero de los residuos"),
        tags$ul(
          tags$li(tags$b("H₀:"), " E(e) = 0; ",
                  tags$b("H₁:"), " E(e) ≠ 0."),
          tags$li("Con intercepto en el modelo, ", tags$code("∑eᵢ = 0"),
                  " por construcción; el test no es informativo.")
        ),
        tags$p(HTML(sprintf("n = %d; media de e = %.4f; suma(e) = %.2e.",
                            res$n, res$media, res$suma)))
      )
    } else {
      tags$div(
        class = "well well-sm",
        tags$h4("Media cero de los residuos"),
        tags$ul(
          tags$li(tags$b("H₀:"), " E(e) = 0; ",
                  tags$b("H₁:"), " E(e) ≠ 0.")
        ),
        tags$p(HTML(sprintf("t = %.3f, p-valor = %.4g; n = %d; media de e = %.4f.",
                            res$t, res$p, res$n, res$media))),
        tags$p(if (res$p < 0.05) HTML("<b>Se rechaza H₀</b>: evidencia de media no nula.")
               else HTML("<b>No se rechaza H₀</b>: compatible con media cero."))
      )
    }
  })
  
  output$p6_txt_reset <- renderUI({
    tags$div(
      class = "well well-sm",
      h4("Interpretación — Especificación (RESET) "),
      HTML(paste0(
        "<ul>",
        "<li><b>Hipótesis:</b> H<sub>0</sub>: el modelo está bien especificado (lineal en parámetros). ",
        "H<sub>1</sub>: faltan términos no lineales / mala especificación.</li>",
        "<li><b>Resultado:</b> RESET = <b>11.012</b>, df<sub>1</sub> = 2, df<sub>2</sub> = 36, ",
        "p-value = <b>0.000186</b>.</li>",
        "<li><b>Lectura:</b> p ≪ 0.05 ⇒ <b>se rechaza H<sub>0</sub></b>. Hay evidencia de ",
        "<b>falta de especificación</b>. En este contexto, conviene explorar ",
        "<b>interacciones edad×tanque</b> (edad:temp) y/o curvatura adicional (p.ej., edad³), ",
        "además de revisar supuestos (p. ej., varianza no constante) que también pueden gatillar ",
        "un RESET significativo.</li>",
        "<li><b>Conclusión:</b> el cuadrático mejora al lineal, pero <b>aún podría estar incompleto</b>; ",
        "evaluar interacciones y/o formas funcionales más flexibles.</li>",
        "</ul>"
      ))
    )
  })
  
  
  output$p6_txt_dw <- renderUI({
    tags$div(
      class = "well well-sm",
      h4("Interpretación — Independencia (Durbin–Watson) "),
      HTML(paste0(
        "<ul>",
        "<li><b>Hipótesis:</b> H<sub>0</sub>: ρ<sub>1</sub> = 0 (sin autocorrelación de orden 1). ",
        "H<sub>1</sub>: ρ<sub>1</sub> ≠ 0 (o &gt; 0 según el contraste reportado).</li>",
        "<li><b>Resultado:</b> DW = <b>0.733</b>, p-value = <b>1.63e-08</b> (alternativa: autocorrelación positiva).</li>",
        "<li><b>Lectura:</b> DW muy por debajo de 2 y p ≪ 0.05 ⇒ <b>fuerte autocorrelación positiva</b> en los residuos. ",
        "Dado el muestreo cada 14 días, la dependencia temporal es plausible.</li>",
        "<li><b>Conclusión:</b> se <b>viola la independencia</b>. Para corregir se podrían incluir <b>términos/efectos temporales</b> (bloques por fecha).</li>",
        "</ul>"
      ))
    )
  })
  
 
  output$p6_txt_media0 <- renderUI({
    tags$div(
      class = "well well-sm",
      h4("Interpretación — Media cero de los residuos "),
      HTML(paste0(
        "<ul>",
        "<li><b>Hipótesis:</b> H<sub>0</sub>: E(e) = 0; H<sub>1</sub>: E(e) ≠ 0.</li>",
        "<li><b>Resultado:</b> con intercepto en el modelo, ",
        "&sum;e<sub>i</sub> = 0 por construcción. Aquí n = 44, media(e) ≈ <b>−0.0000</b>, ",
        "suma(e) ≈ <b>−2.05e-15</b>.</li>",
        "<li><b>Conclusión:</b> La media se cumple numéricamente ~ 0, como se espera.</li>",
      ))
    )
  })
  
  
  # --- P6: Mahalanobis bivariada (edad, largo) con χ² df=2 al 95% ---
  output$p6_maha_biv_plot <- renderPlot({
    # Usa la misma función helper que en P3:
    # identificar_outliers_bivariados(datos, "edad", "largo", alpha = 0.05, robust = FALSE)
    res <- identificar_outliers_bivariados(datos, "edad", "largo", alpha = 0.05, robust = FALSE)
    
    ggplot(datos, aes(x = edad, y = largo)) +
      geom_point(alpha = 0.75, color = "grey40") +
      geom_point(data = dplyr::filter(res$resumen, flag),
                 aes(x = x, y = y), color = "#d62728", size = 2.8) +
      ggrepel::geom_text_repel(
        data = dplyr::filter(res$resumen, flag),
        aes(x = x, y = y, label = id), size = 3, color = "#d62728"
      ) +
      labs(
        title = "Outliers bivariados por distancia de Mahalanobis (cuadrático)",
        subtitle = paste0("Umbral χ²(df=2, 0.95) = ", round(res$umbral, 2)),
        x = "Edad (días)", y = "Largo (cm)"
      ) +
      theme_minimal()
  })
  
  
  # --- Server: Pregunta 7 (agrega estos reactivos y outputs) ---
  p7_mod_quad <- reactive({
    req(exists("datos"))
    lm(largo ~ edad + I(edad^2) + temp, data = datos)
  })
  
  p7_diag <- reactive({
    fit <- p7_mod_quad()
    n <- nrow(datos)
    cook_thr <- 4 / n
    tibble::tibble(
      id   = seq_len(n),
      cook = cooks.distance(fit),
      flag = cook > cook_thr
    ) |>
      dplyr::mutate(influyente = dplyr::if_else(flag, "Sí", "No"),
                    cook_thr = cook_thr)
  })
  
  
  
  # ==================== PREGUNTA 7 — Influencia (modelo cuadrático) ====================
  
  # Modelo cuadrático: largo ~ edad + edad^2 + temp
  p7_fit_quad <- reactive({
    req(exists("datos"))
    lm(largo ~ edad + I(edad^2) + temp, data = datos)
  })
  
  # Todas las métricas de influencia + umbrales estándar
  p7_influence <- reactive({
    fit <- p7_fit_quad()
    n   <- stats::nobs(fit)
    p   <- length(coef(fit))            # incluye intercepto
    
    cook    <- cooks.distance(fit)
    dfits_v <- dffits(fit)
    covr    <- covratio(fit)
    dfb_mat <- dfbetas(fit)
    
    thr_cook  <- 4/(n - p - 1)          # criterio de Cook recomendado
    thr_dfits <- 2*sqrt(p/n)            # regla usual
    thr_covr  <- 3*p/n                  # |COVRATIO-1| > 3p/n
    thr_dfb   <- 2/sqrt(n)              # por coeficiente
    
    tibble::tibble(
      id        = seq_len(n),
      cook      = as.numeric(cook),
      dfits     = as.numeric(dfits_v),
      covratio  = as.numeric(covr),
      dfb_hits  = rowSums(abs(dfb_mat) > thr_dfb),      # cuántos coef > 2/√n
      flag_cook = cook > thr_cook,
      flag_dfits= abs(dfits_v) > thr_dfits,
      flag_covr = abs(covr - 1) > thr_covr,
      flag_dfb  = apply(abs(dfb_mat) > thr_dfb, 1, any),
      thr_cook  = thr_cook,
      thr_dfits = thr_dfits,
      thr_covr  = thr_covr,
      thr_dfb   = thr_dfb
    )
  })
  
  # --- Cook: ranking 
  output$p7_cook_rank <- renderPlot({
    dg <- p7_influence() |>
      dplyr::arrange(dplyr::desc(cook)) |>
      dplyr::mutate(id_f = factor(id, levels = id))
    thr <- unique(dg$thr_cook)[1]
    labs_df <- dplyr::filter(dg, flag_cook)
    
    g <- ggplot(dg, aes(x = id_f, y = cook, color = flag_cook)) +
      geom_segment(aes(xend = id_f, y = 0, yend = cook), linewidth = 0.6, alpha = .85) +
      geom_point(size = 2.3) +
      geom_hline(yintercept = thr, linetype = 2) +
      scale_color_manual(values = c("FALSE" = "grey65", "TRUE" = "#d62728")) +
      labs(title = "Cook — ranking (mayor a menor)",
           subtitle = paste0("Umbral 4/(n − p − 1) = ", round(thr, 4)),
           x = "Observaciones (ordenadas)", y = "Cook's D", color = "Supera umbral") +
      theme_minimal() + theme(axis.text.x = element_blank())
    
    if (nrow(labs_df) > 0) {
      g <- g + geom_text(
        data = labs_df, aes(label = id),
        vjust = -0.6, size = 3.2, check_overlap = TRUE, show.legend = FALSE
      )
    }
    g
  })
  
  # --- DFITS: ranking por |DFITS| 
  output$p7_dfits_rank <- renderPlot({
    dg <- p7_influence() |>
      dplyr::mutate(abs_dfits = abs(dfits)) |>
      dplyr::arrange(dplyr::desc(abs_dfits)) |>
      dplyr::mutate(id_f = factor(id, levels = id))
    thr <- unique(dg$thr_dfits)[1]
    labs_df <- dplyr::filter(dg, flag_dfits)
    
    g <- ggplot(dg, aes(x = id_f, y = abs_dfits, color = flag_dfits)) +
      geom_segment(aes(xend = id_f, y = 0, yend = abs_dfits), linewidth = 0.6, alpha = .85) +
      geom_point(size = 2.3) +
      geom_hline(yintercept = thr, linetype = 2) +
      scale_color_manual(values = c("FALSE" = "grey65", "TRUE" = "#9467bd")) +
      labs(title = "DFITS — ranking por |DFITS|",
           subtitle = paste0("Umbral 2√(p/n) = ", round(thr, 4)),
           x = "Observaciones (ordenadas)", y = "|DFITS|", color = "Supera umbral") +
      theme_minimal() + theme(axis.text.x = element_blank())
    
    if (nrow(labs_df) > 0) {
      g <- g + geom_text(
        data = labs_df, aes(label = id),
        vjust = -0.6, size = 3.2, check_overlap = TRUE, show.legend = FALSE
      )
    }
    g
  })
  
  # --- COVRATIO: distancia a 1 
  output$p7_covratio_rank <- renderPlot({
    dg <- p7_influence() |>
      dplyr::mutate(dist = abs(covratio - 1)) |>
      dplyr::arrange(dplyr::desc(dist)) |>
      dplyr::mutate(id_f = factor(id, levels = id))
    thr <- unique(dg$thr_covr)[1]
    labs_df <- dplyr::filter(dg, flag_covr)
    
    g <- ggplot(dg, aes(x = id_f, y = dist, color = flag_covr)) +
      geom_segment(aes(xend = id_f, y = 0, yend = dist), linewidth = 0.6, alpha = .85) +
      geom_point(size = 2.3) +
      geom_hline(yintercept = thr, linetype = 2) +
      scale_color_manual(values = c("FALSE" = "grey65", "TRUE" = "#1f77b4")) +
      labs(title = "COVRATIO — distancia a 1 (|COVRATIO−1|)",
           subtitle = paste0("Umbral 3p/n = ", round(thr, 4)),
           x = "Observaciones (ordenadas)", y = "|COVRATIO−1|", color = "Supera umbral") +
      theme_minimal() + theme(axis.text.x = element_blank())
    
    if (nrow(labs_df) > 0) {
      g <- g + geom_text(
        data = labs_df, aes(label = id),
        vjust = -0.6, size = 3.2, check_overlap = TRUE, show.legend = FALSE
      )
    }
    g
  })
  
  # --- DFBETAS: nº de coeficientes sobre el corte 2/√n 
  output$p7_dfb_rank <- renderPlot({
    dg <- p7_influence() |>
      dplyr::arrange(dplyr::desc(dfb_hits)) |>
      dplyr::mutate(id_f = factor(id, levels = id))
    thr <- unique(dg$thr_dfb)[1]
    labs_df <- dplyr::filter(dg, flag_dfb)
    
    g <- ggplot(dg, aes(x = id_f, y = dfb_hits, color = flag_dfb)) +
      geom_segment(aes(xend = id_f, y = 0, yend = dfb_hits), linewidth = 0.6, alpha = .85) +
      geom_point(size = 2.3) +
      scale_color_manual(values = c("FALSE" = "grey65", "TRUE" = "#e15759")) +
      labs(title = "DFBETAS — Nº de coeficientes sobre el corte (2/√n)",
           subtitle = paste0("Corte |DFBETA| > ", round(thr, 4)),
           x = "Observaciones (ordenadas)", y = "Nº de coeficientes > 2/√n", color = "Tiene alguno > corte") +
      theme_minimal() + theme(axis.text.x = element_blank())
    
    if (nrow(labs_df) > 0) {
      g <- g + geom_text(
        data = labs_df, aes(label = id),
        vjust = -0.6, size = 3.2, check_overlap = TRUE, show.legend = FALSE
      )
    }
    g
  })
  
  # --- Gráfico de dispersión (cuadrático) 
  output$p7_plot_scatter <- renderPlot({
    dg <- p7_influence()
    thr <- unique(dg$thr_cook)[1]
    dat_flag <- dplyr::left_join(
      datos %>% dplyr::mutate(id = dplyr::row_number()),
      dg %>% dplyr::select(id, flag_cook),
      by = "id"
    )
    
    ggplot(dat_flag, aes(x = edad, y = largo, color = temp)) +
      geom_point(alpha = 0.75) +
      geom_smooth(method = "lm", formula = y ~ poly(x, 2), se = FALSE, linewidth = 1) +
      geom_point(data = dplyr::filter(dat_flag, flag_cook),
                 shape = 21, stroke = 1.2, fill = NA, size = 3, color = "black") +
      ggrepel::geom_text_repel(
        data = dplyr::filter(dat_flag, flag_cook),
        aes(label = id), color = "black", size = 3, min.segment.length = 0
      ) +
      labs(title = "Largo vs Edad — líneas por tanque (modelo cuadrático)",
           subtitle = paste0("Influyentes según Cook (4/(n−p−1) = ", round(thr, 4), ")"),
           x = "Edad (días)", y = "Largo (cm)", color = "Tanque") +
      theme_minimal()
  })
  
  # --- P7: Interpretación integrada (DFITS, COVRATIO, DFBETAS, Cook + scatter) ---
  output$p7_interpretacion <- renderUI({
    HTML('
  <div style="margin-top:14px">
    <h4>Interpretación — P7: puntos influyentes (modelo cuadrático)</h4>

    <ul>
      <li><b>DFITS (ranking por |DFITS|):</b> se marca el umbral <code>2·√(p/n)</code>. Se observa una observación
      muy por encima del corte: <b>#34</b>. DFITS indica cuánto cambia el <u>valor ajustado</u> de esa misma fila si se deja fuera;
      por tanto, #34 es un candidato claro a revisión.</li>

      <li><b>COVRATIO (distancia a 1):</b> se contrasta <code>|COVRATIO − 1|</code> con el corte <code>3p/n</code>. Aparecen
      pocas por encima del umbral (entre ellas, <b>#34</b> y alguna secundaria como <b>#2</b>). Esto sugiere que al eliminar
      esas filas cambia de forma apreciable la <u>precisión</u> global de los coeficientes.</li>

      <li><b>DFBETAS (n.º de coeficientes &gt; 2/√n):</b> para cada observación se cuenta cuántos coeficientes superan el corte.
      La <b>#34</b> afecta a varios (hasta 4), y en menor medida aparecen <b>#23</b>, <b>#2</b>, <b>#17</b> y <b>#43</b> con 1–2 parámetros
      por encima. Esto indica que esas filas pueden mover puntualmente algunos efectos del modelo (edad, edad² o niveles de tanque).</li>

      <li><b>Distancia de Cook (ranking — criterio global):</b> se usa el umbral <code>4/(n−p−1)</code>. La observación
      <b>#34</b> queda <u>claramente</u> por encima del corte; el resto está por debajo. Cook resume el impacto conjunto
      (residuo + leverage) sobre <i>todas</i> las predicciones, por eso es el estándar para priorizar qué revisar primero.</li>

      <li><b>Dispersión Largo–Edad con líneas cuadráticas por tanque (y puntos influyentes de Cook):</b> las curvas confirman
      el patrón biológico esperado (crecimiento rápido y luego desaceleración). Los puntos marcados como influyentes aparecen
      en zonas periféricas respecto de la tendencia de su tanque (poca vecindad de datos o valores atípicos), lo que explica su peso.</li>
    </ul>



    <p><b>Conclusión:</b> la observación <b>#34</b> es <u>claramente influyente</u> en el modelo cuadrático (supera Cook y también destaca en DFITS/DFBETAS/COVRATIO).
    Como casos secundarios aparecen <b>#2</b>, <b>#23</b>, <b>#17</b> y <b>#43</b>. No se eliminan automáticamente: primero se
    verifica consistencia del registro (edad, tanque, unidades, medición) y se realiza un <i>análisis de sensibilidad</i> (re–ajustar con/sin ellas).
    Si son observaciones válidas, el modelo debe ser capaz de explicarlas; si hay errores, corresponde corregir o excluir con respaldo.</p>
  </div>')
  })
  
  
  
  # --- Server: Pregunta 8 
  p8_models <- reactive({
    req(exists("datos"))
    mod_lin  <- lm(largo ~ edad + temp, data = datos)                         # (backward ≡ completo aquí)
    mod_quad <- lm(largo ~ edad + I(edad^2) + temp, data = datos)
    tibble::tibble(
      nombre = c("Lineal", "Cuadrático"),
      fit    = list(mod_lin, mod_quad),
      AIC    = c(AIC(mod_lin),  AIC(mod_quad)),
      BIC    = c(BIC(mod_lin),  BIC(mod_quad))
    )
  })
  
  p8_best <- reactive({
    tbl <- p8_models()
    idx_aic <- which.min(tbl$AIC)
    idx_bic <- which.min(tbl$BIC)
    
    list(
      by_aic_name = tbl$nombre[idx_aic],
      by_bic_name = tbl$nombre[idx_bic],
      best_fit    = tbl$fit[[idx_aic]],
      crit_table  = tbl
    )
  })
  
  output$p8_best_model <- renderValueBox({
    b <- p8_best()
    valueBox(value = b$by_aic_name,
             subtitle = "Mejor modelo según AIC",
             icon = icon("trophy"), color = "teal")
  })
  
  output$p8_best_aic <- renderValueBox({
    m <- p8_models()
    valueBox(value = round(min(m$AIC), 2),
             subtitle = "Mínimo AIC",
             icon = icon("gauge"), color = "olive")
  })
  
  output$p8_best_bic <- renderValueBox({
    m <- p8_models()
    valueBox(value = round(min(m$BIC), 2),
             subtitle = "Mínimo BIC",
             icon = icon("chart-bar"), color = "aqua")
  })
  
  output$p8_tab_criterios <- renderTable({
    b <- p8_best()
    b$crit_table |>
      dplyr::select(nombre, AIC, BIC) |>
      dplyr::mutate(AIC = round(AIC, 3), BIC = round(BIC, 3)) |>
      dplyr::rename(Modelo = nombre)
  }, striped = TRUE, bordered = TRUE, digits = 3)
  
  output$p8_tab_coefs <- renderTable({
    fit <- p8_best()$best_fit
    broom::tidy(fit, conf.int = TRUE) |>
      dplyr::mutate(dplyr::across(c(estimate, std.error, conf.low, conf.high, statistic, p.value),
                                  ~round(.x, 4)))
  }, striped = TRUE, bordered = TRUE, digits = 4)
  
  output$p8_plot_fit <- renderPlot({
    fit <- p8_best()$best_fit
    
    
    ed_seq <- seq(min(datos$edad, na.rm = TRUE),
                  max(datos$edad, na.rm = TRUE), length.out = 200)
    grid <- tidyr::expand_grid(
      edad = ed_seq,
      temp = levels(datos$temp)
    ) |>
      dplyr::mutate(pred = predict(fit, newdata = cur_data_all()))
    
    
    n   <- nrow(datos)
    p   <- length(coef(fit))              # incluye intercepto
    thr <- 4 / (n - p - 1)
    
    cd  <- cooks.distance(fit)
    datos_plot <- datos |>
      dplyr::mutate(
        id   = dplyr::row_number(),
        cook = as.numeric(cd),
        flag = cook > thr
      )
    
    ggplot() +
      geom_point(data = datos_plot, aes(x = edad, y = largo, color = temp), alpha = 0.6) +
      ggrepel::geom_text_repel(
        data = dplyr::filter(datos_plot, flag),
        aes(x = edad, y = largo, label = id),
        size = 3
      ) +
      geom_line(data = grid, aes(x = edad, y = pred, color = temp), linewidth = 1.05) +
      labs(
        title = "Curvas ajustadas y datos observados (modelo seleccionado)",
        subtitle = paste0("Outliers etiquetados por la Distancia de Cook (umbral 4/(n−p−1) = ",
                          round(thr, 4), ")"),
        x = "Edad (días)", y = "Largo (cm)", color = "Temp"
      ) +
      theme_minimal()
  })
  
  
  
  output$p8_tab_metrics <- renderTable({
    fit <- p8_best()$best_fit
    
    # Métricas y tests
    res   <- residuals(fit)
    rmse  <- sqrt(mean(res^2, na.rm = TRUE))
    r2a   <- summary(fit)$adj.r.squared
    bp    <- lmtest::bptest(fit)
    shap  <- shapiro.test(rstandard(fit))
    
    # Cook: umbral correcto 4/(n − p − 1)
    n     <- nrow(datos)
    p     <- length(coef(fit))                 # incluye intercepto
    cookD <- cooks.distance(fit)
    thr   <- 4 / (n - p - 1)
    maxC  <- max(cookD, na.rm = TRUE)
    
    tibble::tibble(
      Metrica = c("RMSE", "R² ajustado", "Breusch–Pagan p-value",
                  "Shapiro–Wilk p-value", "Máx. Distancia de Cook", "Umbral (4/(n−p−1))"),
      Valor   = c(round(rmse, 4),
                  round(r2a, 4),
                  round(bp$p.value, 5),
                  round(shap$p.value, 5),
                  round(maxC, 5),
                  round(thr, 5))
    )
  }, striped = TRUE, bordered = TRUE, digits = 5)
  
  
  output$p8_txt_conclusiones <- renderUI({
    tags$div(
      class = "well well-sm",
      h4("Conclusiones globales"),
      tags$ul(
        tags$li(HTML("Se <b>distingue la temperatura</b> de cada observación por color (1=rojo, 2=verde, 3=azul, 4=lila) y las <b>curvas ajustadas</b> del modelo cuadrático usan los mismos colores, tal como pide el enunciado.")),
        tags$li(HTML("Las <b>observaciones influyentes</b> quedan <b>etiquetadas</b> con su ID cuando su Distancia de Cook supera el umbral teórico ",
                     "<code>4/(n−p−1)</code>. En esta base aparece, al menos, la #34 (y según vista, ocasionalmente la #44)."))
      ),
      h4("Relación entre variables"),
      tags$ul(
        tags$li(HTML("La relación <b>largo–edad</b> es <b>curva cóncava</b>: el largo aumenta rápido al inicio y luego el crecimiento marginal se desacelera (término <code>edad</code> positivo y <code>edad^2</code> negativo).")),
        tags$li(HTML("Las curvas por temperatura (tanque) son similares para <b>1–3</b>; en cambio, el <b>tanque 4</b> (lila) queda <b>consistentemente por debajo</b>, mostrando peces más cortos a igual edad."))
      ),
      h4("Calidad del ajuste y supuestos"),
      tags$ul(
        tags$li(HTML("<b>R² ajustado ≈ 0.956</b> y <b>RMSE ≈ 2.58 cm</b>: el ajuste es alto y los errores típicos de predicción son bajos.")),
        tags$li(HTML("<b>Normalidad</b> de residuos compatible (Shapiro–Wilk p ≈ 0.61).")),
        tags$li(HTML("<b>Heterocedasticidad</b> presente (Breusch–Pagan p ≈ 0.0016): conviene reportar <i>errores estándar robustos</i> (p.ej., HC3) o modelar varianza."))
      ),
      h4("Observaciones a revisar"),
      tags$ul(
        tags$li(HTML("La observación <b>#34</b> supera el umbral de Cook (máx. Cook ≈ 0.326 &gt; umbral ≈ 0.108). Se sugiere analizar su impacto (ajuste con y sin #34) y confirmar el dato.")),
        tags$li(HTML("El <b>tanque 4</b> merece evaluación operativa (condiciones térmicas, densidad, alimentación): su efecto es negativo y significativo en el modelo."))
      )
      
    )
  })
  
  # --- LOGICA DEL REPORTE PDF ---
  output$descargar_reporte <- downloadHandler(
    filename = function() {
      paste("Informe_Peces_", Sys.Date(), ".pdf", sep = "")
    },
    content = function(file) {
      # Muestra una notificación de progreso mientras se genera
      id <- showNotification("Generando reporte PDF...", duration = NULL, closeButton = FALSE)
      on.exit(removeNotification(id), add = TRUE)
      
      # 1. Copiar el .Rmd a un directorio temporal para evitar problemas de permisos
      tempReport <- file.path(tempdir(), "reporte.Rmd")
      file.copy("reporte.Rmd", tempReport, overwrite = TRUE)
      if (file.exists("peces.txt")) file.copy("peces.txt", file.path(tempdir(), "peces.txt"), overwrite = TRUE)
      if (dir.exists("assets")) {
        dir.create(file.path(tempdir(), "assets"), showWarnings = FALSE, recursive = TRUE)
        file.copy(list.files("assets", full.names = TRUE), file.path(tempdir(), "assets"), overwrite = TRUE)
      }
      
      # Renderizar
      # ... dentro de content = function(file) ...
      
      # Renderizar
      rmarkdown::render(
        input = tempReport,
        output_file = file,
        params = list(
          datos = datos,
          
          # --- P1 & P2 ---
          p1_sum = p1_sum_temp(),
          p2_fit = p2_fit(),
          p2_metricas = p2_metrics,
          
          # --- P3 (Diagnósticos Lineal) ---
          p3_modelo = p2_fit()$bwd,
          
          # --- P4 (Influencia Lineal) ---
          p4_datos_inf = p4_influence(),
          
          # --- P5 (Comparación) ---
          p5_mods = p5_models(),
          p5_metricas = p5_metrics,
          
          # --- NUEVO: P6, P7 y P8 ---
          
          # P6: Pasamos el modelo cuadrático reactivo
          p6_modelo = p6_mod_quad(),
          
          # P7: Pasamos los datos de influencia cuadrática
          p7_datos_inf = p7_influence(),
          
          # P8: Pasamos el objeto con el mejor modelo final
          p8_best = p8_best()
        ),
        envir = environment()
      )
    }
  )
  
  
  
  
}

# -----------------------------------------------------------------------------

# Lanzar App

shinyApp(ui, server)

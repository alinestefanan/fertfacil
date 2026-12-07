library(shiny)
library(tidyverse)
library(plotly)
library(geobr)
library(sf)
library(leaflet)
library(googledrive)
# Desativar autenticação se o link for público
drive_deauth()
fertfacil_dataframe <- read.csv(drive_download(as_id("https://drive.google.com/file/d/1REP1AMnqrWxjLw_vTizrpyHZSmlocmVf/view?usp=sharing"), overwrite = TRUE)$local_path, stringsAsFactors = FALSE, check.names = FALSE,encoding = "latin1")

ordem_niveis <- c("Muito Baixo", "Baixo", "Médio", "Médio a Muito Alto", "Alto")
ordem_variaveis <- c(
  "Teor de fósforo (P) para Grupo 2: Culturas exigentes (teor crítico igual grãos)",
  "Teor de potássio (K) para Grupo 2: Culturas exigentes (teor crítico igual grãos)",
  "pH", 
  "MO%"#, 
  # "Cu", 
  # "Zn",
  # "B",
  # "Mn"
)

df <- fertfacil_dataframe %>%
  filter(
    Nível != "Total",
    `Variável` %in% ordem_variaveis
  )%>%
  mutate(
    Regional = trimws(as.character(Regional)),
    Nível = factor(Nível, levels = ordem_niveis),
    `Variável` = factor(`Variável`, levels = rev(ordem_variaveis))
  )

regionais <- sort(unique(df$Regional))
profundidade <- unique(df$Profundidade)

df_csv <- read.csv(drive_download(as_id("https://drive.google.com/file/d/1-ZveqAEHd2yXqp8A5oczSil4OIy2V_yP/view?usp=sharing"), overwrite = TRUE)$local_path, stringsAsFactors = FALSE, check.names = FALSE,encoding = "latin1")

col <- c(2, 8)
colnames(df_csv)[col] <- c("ibge_csv", "regiao")

df_csv <- df_csv %>%
  mutate(
    ibge_6 = substr(trimws(as.character(ibge_csv)), 1, 6),
    regiao = trimws(as.character(regiao))
  ) %>%
  distinct(ibge_6, .keep_all = TRUE)

rs_mapa <- read_municipality(code_muni = "RS", year = 2022, showProgress = FALSE) %>%
  st_transform(4326) %>%
  mutate(ibge_6 = substr(as.character(code_muni), 1, 6)) %>%
  left_join(df_csv, by = "ibge_6") %>%
  mutate(regiao = ifelse(is.na(regiao), "Sem Região", regiao))

regioes_mapa <- sort(unique(rs_mapa$regiao))
regioes_mapa <- regioes_mapa[regioes_mapa != "Sem Região"]

paleta <- colorFactor(
  palette = "Set2",
  domain = regioes_mapa,
  na.color = "#E0E0E0"
)

# ==============================================================================
# 2. INTERFACE DO USUÁRIO (UI)
# ==============================================================================
ui <- fluidPage(
  titlePanel("FertFacil - Análise Regional Emater/RS-Ascar"),
  
  fluidRow(
    # Coluna Lateral: Filtros + Mapa em Miniatura
    column(
      width = 4,
      wellPanel(
        helpText("Filtre os dados para ajustar a análise:"),
        selectizeInput(
          "filtro_regiao",
          "Selecione o escritório regional:",
          choices = regionais,
          selected = regionais[1],
          multiple = FALSE
        ),
        hr(),
        checkboxGroupInput(
          "filtro_profundidade",
          "Profundidade:",
          choices = profundidade,
          selected = profundidade
        ),
        hr(),
        strong("Localização da Regional:"),
        br(), br(),
        leafletOutput("mapa_rs", height = "400px"),
        helpText("Clique em um município no mapa para trocar a regional.")
      )
    ),
    
    # Coluna Principal: Gráficos de Fertilidade
    column(
      width = 8,
      uiOutput("painel_abas_graficos")
    )
  )
)

# ==============================================================================
# 3. LÓGICA DO SERVIDOR (SERVER)
# ==============================================================================
server <- function(input, output, session) {
  
  # 3.1 Dados filtrados para os gráficos
  dados_filtrados <- reactive({
    req(input$filtro_regiao, input$filtro_profundidade)
    
    df %>%
      filter(
        Regional == input$filtro_regiao,
        Profundidade %in% input$filtro_profundidade
      )
  })
  
  # 3.2 Estrutura dinâmica dos containers de gráficos por profundidade
  output$painel_abas_graficos <- renderUI({
    req(dados_filtrados())
    
    profs_disponiveis <- unique(dados_filtrados()$Profundidade)
    
    lista_graficos <- lapply(profs_disponiveis, function(prof) {
      plot_id <- paste0("grafico_prof_", make.names(prof))
      tagList(
        h4(paste("Profundidade:", prof)),
        plotlyOutput(plot_id, height = "450px"),
        hr()
      )
    })
    
    tabsetPanel(
      id = "abas_analise",
      tabPanel(
        paste0("Regional: ", input$filtro_regiao),
        br(),
        do.call(tagList, lista_graficos)
      )
    )
  })
  
  # 3.3 Renderiza cada gráfico de profundidade
  observe({
    req(dados_filtrados())
    
    profs_disponiveis <- unique(dados_filtrados()$Profundidade)
    
    cores_niveis <- c(
      "Muito Baixo"        = "indianred2",
      "Baixo"              = "sandybrown",
      "Médio"              = "gold",
      "Médio a Muito Alto" = "yellowgreen",
      "Alto"               = "darkolivegreen4"
    )
    
    lapply(profs_disponiveis, function(prof) {
      plot_id <- paste0("grafico_prof_", make.names(prof))
      
      output[[plot_id]] <- renderPlotly({
        dados_resumo <- dados_filtrados() %>%
          filter(Profundidade == prof) %>%
          group_by(`Variável`) %>%
          mutate(
            Total = sum(`Frequência absoluta`, na.rm = TRUE),
            Nome_Limpo = recode(
              as.character(`Variável`),
              "Teor de fósforo (P) para Grupo 2: Culturas exigentes (teor crítico igual grãos)" = "P%",
              "Teor de potássio (K) para Grupo 2: Culturas exigentes (teor crítico igual grãos)" = "K%",
              "pH"  = "pH",
              "MO%" = "MO%"#,
              # "Cu"  = "Cu",
              # "Zn"  = "Zn",
              # "B"   = "B",
              # "Mn"  = "Mn"
            ),
            Variavel_Label = paste0(Nome_Limpo, " (n = ", format(Total, big.mark = "."), ")"),
            Variavel_Label = factor(Variavel_Label, levels = unique(Variavel_Label[order(`Variável`)]))
          ) %>%
          ungroup() %>%
          mutate(
            Percentual = `Frequência relativa`,
            Texto_Tooltip = paste0(
              "<b>Variável:</b> ", Nome_Limpo, "<br>",
              "<b>Nível:</b> ", Nível, "<br>",
              "<b>Frequência absoluta:</b> ", format(`Frequência absoluta`, big.mark = ".", decimal.mark = ","), "<br>",
              "<b>Proporção:</b> ", Percentual, "<br>"
            )
          )
        
        p <- ggplot(dados_resumo, aes(x = `Frequência absoluta`, y = Variavel_Label, fill = Nível, text = Texto_Tooltip)) +
          geom_col(position = position_fill(reverse = TRUE)) +
          scale_x_continuous(labels = scales::percent) +
          scale_fill_manual(values = cores_niveis, drop = FALSE) +
          labs(
            x = "Frequência relativa",
            y = "Variável",
            fill = "Nível"
          ) +
          theme_minimal()
        
        ggplotly(p, tooltip = "text") %>%
          layout(xaxis = list(tickformat = ".0%"))
      })
    })
  })
  
  # 3.4 Renderiza o Mapa em Miniatura
  output$mapa_rs <- renderLeaflet({
    leaflet(rs_mapa, options = leafletOptions(attributionControl = FALSE)) %>%
      addProviderTiles(providers$Esri.WorldGrayCanvas) %>%
      addPolygons(
        layerId = ~code_muni,
        fillColor = ~ifelse(regiao == "Sem Região", "#E0E0E0", paleta(regiao)),
        weight = 0.8,
        opacity = 1,
        color = "white",
        fillOpacity = 0.65,
        label = ~paste0(name_muni, " (", regiao, ")"),
        highlightOptions = highlightOptions(
          weight = 2,
          color = "#333333",
          bringToFront = TRUE
        )
      )
  })
  
  # 3.5 Sincroniza o zoom e destaque da miniatura com o filtro de regional
  observe({
    req(input$filtro_regiao)
    regiao_atual <- input$filtro_regiao
    
    proxy <- leafletProxy("mapa_rs") %>%
      clearGroup("destaque")
    
    dados_regiao <- rs_mapa %>% filter(regiao == regiao_atual)
    
    if (nrow(dados_regiao) > 0) {
      bbox <- st_bbox(dados_regiao)
      
      proxy %>%
        addPolygons(
          data = dados_regiao,
          group = "destaque",
          fillColor = ~paleta(regiao),
          weight = 2,
          opacity = 1,
          color = "#000000",
          fillOpacity = 0.95,
          label = ~paste0(name_muni, " (", regiao, ")"),
          highlightOptions = highlightOptions(
            weight = 2.5,
            color = "#FF0000",
            bringToFront = TRUE
          )
        ) %>%
        fitBounds(bbox[["xmin"]], bbox[["ymin"]], bbox[["xmax"]], bbox[["ymax"]])
    } else {
      bbox <- st_bbox(rs_mapa)
      proxy %>%
        fitBounds(bbox[["xmin"]], bbox[["ymin"]], bbox[["xmax"]], bbox[["ymax"]])
    }
  })
  
  # 3.6 Permite clicar em um município na miniatura para atualizar o filtro
  observeEvent(input$mapa_rs_shape_click, {
    click <- input$mapa_rs_shape_click
    if (!is.null(click$id)) {
      regiao_clicada <- rs_mapa %>%
        filter(code_muni == click$id) %>%
        pull(regiao)
      
      if (length(regiao_clicada) > 0 && regiao_clicada %in% regionais) {
        updateSelectizeInput(session, "filtro_regiao", selected = regiao_clicada)
      }
    }
  })
}

shinyApp(ui = ui, server = server)


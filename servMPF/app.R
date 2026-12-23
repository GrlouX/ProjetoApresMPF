# ==============================================================================
# Principais Serviços do Ministério Público Federal (MPF) — servMPF
# Versão modernizada com bslib (Bootstrap 5), layout responsivo (desktop/mobile),
# linguagem cidadã para leigos e scraping resiliente com cache e fallback.
#
# Pacotes necessários:
# install.packages(c("shiny", "bslib", "bsicons", "rvest", "glue", "shinyscreenshot"))
# ==============================================================================

library(shiny)
library(bslib)
library(bsicons)
library(rvest)
library(glue)
library(shinyscreenshot)

# ------------------------------------------------------------------------------
# 1. Catálogo estruturado dos serviços (linguagem cidadã + metadados de scraping)
# ------------------------------------------------------------------------------
MPF_BASE_URL <- "https://www.mpf.mp.br/mpfservicos"

SERVICOS <- list(
  denuncia = list(
    id        = "denuncia",
    titulo    = "Denúncia",
    publico   = "Pessoas físicas em geral",
    icone     = "megaphone-fill",
    cor       = "#0F4C81",
    css_slug  = "denuncias",
    url       = paste0(MPF_BASE_URL, "/denuncia"),
    pergunta  = "Quero relatar um crime, irregularidade ou violação de direitos",
    resumo    = "Canal para qualquer cidadão comunicar fatos que possam exigir investigação ou atuação do Ministério Público Federal."
  ),
  protocolo = list(
    id        = "protocolo",
    titulo    = "Protocolo",
    publico   = "Pessoas jurídicas e órgãos",
    icone     = "file-earmark-arrow-up-fill",
    cor       = "#0D9488",
    css_slug  = "protocolo",
    url       = paste0(MPF_BASE_URL, "/protocolo"),
    pergunta  = "Sou empresa, instituição ou órgão enviando ofício ou documento",
    resumo    = "Envio eletrônico de documentos, ofícios e representações por pessoas jurídicas e instituições públicas ou privadas."
  ),
  peticao = list(
    id        = "peticao",
    titulo    = "Petição",
    publico   = "Partes e advogados em procedimentos",
    icone     = "journal-text",
    cor       = "#4F46E5",
    css_slug  = "peticaoassinat",
    url       = paste0(MPF_BASE_URL, "/peticao"),
    pergunta  = "Já participo de um procedimento no MPF e preciso juntar documentos",
    resumo    = "Destinado a partes, interessados e advogados que precisam protocolar petições ou documentos em procedimentos já existentes."
  ),
  ouvidoria = list(
    id        = "ouvidoria",
    titulo    = "Ouvidoria",
    publico   = "Qualquer pessoa",
    icone     = "chat-left-heart-fill",
    cor       = "#D97706",
    css_slug  = "ouvido",
    url       = paste0(MPF_BASE_URL, "/ouvidoria"),
    pergunta  = "Quero fazer uma reclamação, elogio, sugestão ou pedido de informação",
    resumo    = "Canal direto de diálogo para registrar críticas, sugestões, elogios ou dúvidas sobre o atendimento e os serviços do MPF."
  ),
  lgpd = list(
    id        = "lgpd",
    titulo    = "LGPD (Dados Pessoais)",
    publico   = "Qualquer pessoa",
    icone     = "shield-lock-fill",
    cor       = "#059669",
    css_slug  = "lgpd",
    url       = paste0(MPF_BASE_URL, "/lgpd"),
    pergunta  = "Quero consultar ou exercer direitos sobre meus dados pessoais",
    resumo    = "Serviço para titulares solicitarem informações, correções ou esclarecimentos sobre o tratamento de dados pessoais no MPF."
  )
)

OPCOES_SERVICOS <- setNames(
  names(SERVICOS),
  vapply(SERVICOS, function(s) paste0(s$titulo, " — ", s$publico), character(1))
)

# ------------------------------------------------------------------------------
# 2. Scraping único (cacheado) com tratamento de erro e fallback seguro
# ------------------------------------------------------------------------------
carregar_html_mpf <- function() {
  tryCatch(
    read_html(MPF_BASE_URL),
    error = function(e) NULL
  )
}

extrair_detalhes_servico <- function(html_doc, servico) {
  if (is.null(html_doc)) {
    return(list(titulo = servico$titulo, lista_html = NULL, origem_online = FALSE))
  }

  tryCatch({
    xpath_card <- glue("//*[@class='card-servico3 link-{servico$css_slug}-card']")
    card_node  <- html_doc |> html_elements(xpath = xpath_card)

    titulo_extraido <- card_node |> html_elements("h3") |> html_text2()
    lista_extraida  <- card_node |> html_elements("ul")

    list(
      titulo        = if (length(titulo_extraido) > 0 && nzchar(titulo_extraido[1])) titulo_extraido[1] else servico$titulo,
      lista_html    = if (length(lista_extraida) > 0) as.character(lista_extraida[1]) else NULL,
      origem_online = length(lista_extraida) > 0
    )
  }, error = function(e) {
    list(titulo = servico$titulo, lista_html = NULL, origem_online = FALSE)
  })
}

# ------------------------------------------------------------------------------
# 3. Tema moderno (Bootstrap 5 + Inter) e CSS responsivo (desktop e celular)
# ------------------------------------------------------------------------------
tema_mpf <- bs_theme(
  version      = 5,
  bg           = "#F8FAFC",
  fg           = "#0F172A",
  primary      = "#0F4C81",
  secondary    = "#475569",
  base_font    = font_google("Inter"),
  heading_font = font_google("Inter")
)

css_custom <- "
  .mpf-hero-badge {
    display: inline-flex; align-items: center; gap: 6px;
    background: #E0F2FE; color: #0369A1; font-weight: 600;
    font-size: 0.78rem; padding: 4px 12px; border-radius: 999px;
  }
  .mpf-guide-card {
    border: 1px solid #E2E8F0; border-radius: 14px; background: #FFFFFF;
    padding: 16px; transition: all 0.18s ease; cursor: pointer;
    height: 100%; display: flex; flex-direction: column; justify-content: space-between;
  }
  .mpf-guide-card:hover {
    border-color: #0F4C81; box-shadow: 0 6px 18px rgba(15, 76, 129, 0.10);
    transform: translateY(-2px);
  }
  .mpf-service-card {
    border: 1px solid #E2E8F0; border-radius: 16px; background: #FFFFFF;
    box-shadow: 0 2px 8px rgba(15, 23, 42, 0.04); margin-bottom: 18px;
    overflow: hidden;
  }
  .mpf-service-header {
    padding: 16px 20px; border-bottom: 1px solid #F1F5F9;
    display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between; gap: 8px;
  }
  .mpf-service-body { padding: 18px 20px; font-size: 0.95rem; line-height: 1.6; }
  .mpf-service-body ul { padding-left: 1.25rem; margin-top: 10px; margin-bottom: 14px; }
  .mpf-service-body li { margin-bottom: 6px; }
  .mpf-public-pill {
    font-size: 0.75rem; font-weight: 600; padding: 4px 10px;
    border-radius: 999px; background: #F1F5F9; color: #334155;
  }
  .shiny-input-checkboxgroup label { font-size: 0.9rem; padding-top: 3px; padding-bottom: 3px; }
  @media (max-width: 767px) {
    .mpf-service-header, .mpf-service-body { padding: 14px 16px; }
  }
"

# ------------------------------------------------------------------------------
# 4. Interface (UI) responsiva com page_sidebar
# ------------------------------------------------------------------------------
ui <- page_sidebar(
  title = div(
    class = "d-flex align-items-center gap-2",
    bs_icon("bank2", size = "1.2rem"),
    span("Serviços do MPF ao Cidadão", class = "fw-bold")
  ),
  theme = tema_mpf,
  fillable = FALSE,
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$style(HTML(css_custom))
  ),

  sidebar = sidebar(
    title = "Escolha os serviços",
    width = 320,
    open  = list(desktop = "open", mobile = "closed"),

    p(
      class = "text-muted small mb-2",
      "Marque um ou mais serviços abaixo para ver explicações claras e o link oficial de acesso."
    ),

    checkboxGroupInput(
      inputId  = "services",
      label    = NULL,
      choices  = OPCOES_SERVICOS,
      selected = character(0)
    ),

    div(
      class = "d-flex gap-2 mb-3",
      actionButton("select_all", "Todos", class = "btn-outline-primary btn-sm flex-fill"),
      actionButton("clear_all", "Limpar", class = "btn-outline-secondary btn-sm flex-fill")
    ),

    actionButton(
      inputId = "shot",
      label   = tagList(bs_icon("camera"), " Salvar resumo (PNG)"),
      class   = "btn-primary w-100"
    ),

    tags$hr(class = "my-3"),

    div(
      class = "small text-muted",
      tags$div(
        class = "mb-2",
        tags$strong("Fonte oficial: "),
        tags$a(
          href   = "https://www.mpf.mp.br/servicos/carta-de-servicos-ao-cidadao",
          target = "_blank",
          rel    = "noopener noreferrer",
          "Carta de Serviços ao Cidadão"
        )
      ),
      tags$div(
        tags$strong("Portal de serviços: "),
        tags$a(
          href   = MPF_BASE_URL,
          target = "_blank",
          rel    = "noopener noreferrer",
          "MPF Serviços"
        )
      )
    )
  ),

  # Área principal (conteúdo capturado pelo botão Salvar)
  div(
    id = "pageview_wrapper",
    class = "container-fluid px-0 px-md-2 py-2",
    uiOutput("pageview")
  )
)

# ------------------------------------------------------------------------------
# 5. Lógica do Servidor (Server)
# ------------------------------------------------------------------------------
server <- function(input, output, session) {

  # Carrega a página do MPF apenas 1 vez por sessão (evita 5 requisições repetidas)
  html_mpf <- reactiveVal(NULL)
  observe({
    html_mpf(carregar_html_mpf())
  }) |> bindEvent(TRUE, once = TRUE)

  # Ações rápidas: Selecionar todos / Limpar
  observeEvent(input$select_all, {
    updateCheckboxGroupInput(session, "services", selected = names(SERVICOS))
  })

  observeEvent(input$clear_all, {
    updateCheckboxGroupInput(session, "services", selected = character(0))
  })

  # Cliques diretos nos cartões de boas-vindas ("Não sabe qual escolher?")
  lapply(names(SERVICOS), function(id) {
    observeEvent(input[[paste0("pick_", id)]], {
      atual <- input$services
      novo  <- unique(c(atual, id))
      updateCheckboxGroupInput(session, "services", selected = novo)
    })
  })

  # Renderização principal: tela acolhedora (quando vazio) ou cards dos serviços
  output$pageview <- renderUI({
    selecionados <- input$services

    if (is.null(selecionados) || length(selecionados) == 0) {
      return(
        div(
          class = "py-2",
          div(
            class = "mb-4",
            span(class = "mpf-hero-badge mb-2", bs_icon("compass"), " Guia Rápido ao Cidadão"),
            h3(class = "fw-bold mt-2 mb-1", "Qual serviço do MPF você procura hoje?"),
            p(
              class = "text-muted mb-0",
              "Não conhece os termos jurídicos? Toque na situação mais parecida com a sua necessidade ou use o menu lateral para comparar vários serviços."
            )
          ),
          div(
            class = "row g-3",
            lapply(SERVICOS, function(s) {
              div(
                class = "col-12 col-md-6 col-xl-4",
                div(
                  class = "mpf-guide-card",
                  div(
                    div(
                      class = "d-flex align-items-center justify-content-between mb-2",
                      span(
                        style = glue("color: {s$cor};"),
                        bs_icon(s$icone, size = "1.35rem")
                      ),
                      span(class = "mpf-public-pill", s$publico)
                    ),
                    h5(class = "fw-bold mb-1", s$titulo),
                    p(class = "text-muted small mb-3", paste0("\u201c", s$pergunta, "\u201d"))
                  ),
                  actionButton(
                    inputId = paste0("pick_", s$id),
                    label   = tagList("Ver detalhes ", bs_icon("arrow-right-short")),
                    class   = "btn-outline-primary btn-sm w-100"
                  )
                )
              )
            })
          )
        )
      )
    }

    doc <- html_mpf()

    tagList(
      div(
        class = "d-flex flex-wrap align-items-center justify-content-between gap-2 mb-3",
        h4(
          class = "fw-bold mb-0",
          glue("Serviços selecionados ({length(selecionados)})")
        ),
        span(
          class = "text-muted small",
          "Toque nos botões azuis para abrir o serviço oficial em uma nova aba."
        )
      ),
      lapply(selecionados, function(id) {
        s <- SERVICOS[[id]]
        detalhes <- extrair_detalhes_servico(doc, s)

        div(
          class = "mpf-service-card",
          div(
            class = "mpf-service-header",
            style = glue("border-left: 5px solid {s$cor};"),
            div(
              class = "d-flex align-items-center gap-2",
              span(style = glue("color: {s$cor};"), bs_icon(s$icone, size = "1.25rem")),
              h5(class = "fw-bold mb-0", detalhes$titulo)
            ),
            span(class = "mpf-public-pill", s$publico)
          ),
          div(
            class = "mpf-service-body",
            p(class = "mb-2", s$resumo),
            if (!is.null(detalhes$lista_html)) {
              div(
                class = "mt-2",
                tags$div(class = "small fw-semibold text-uppercase text-muted mb-1", "O que você encontra neste serviço (MPF):"),
                HTML(detalhes$lista_html)
              )
            },
            div(
              class = "mt-3 pt-2 border-top d-flex flex-wrap align-items-center justify-content-between gap-2",
              tags$a(
                href   = s$url,
                target = "_blank",
                rel    = "noopener noreferrer",
                class  = "btn btn-primary btn-sm d-inline-flex align-items-center gap-1",
                paste0("Acessar ", s$titulo, " no portal do MPF"),
                bs_icon("box-arrow-up-right")
              ),
              if (!detalhes$origem_online) {
                span(class = "text-muted small", "Exibindo resumo local (portal do MPF indisponível no momento).")
              }
            )
          )
        )
      })
    )
  })

  # Captura de tela com validação amigável
  observeEvent(input$shot, {
    if (is.null(input$services) || length(input$services) == 0) {
      showNotification(
        "Selecione ao menos um serviço antes de salvar o resumo em PNG.",
        type = "warning",
        duration = 4
      )
      return()
    }
    screenshot(filename = "servMPF_resumo", id = "pageview_wrapper")
  })
}

# Executar aplicativo
shinyApp(ui, server)

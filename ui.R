# -----------------------------------------------------------------------------
# UI
# -----------------------------------------------------------------------------
seletor_mes <- function(id, width = "190px") {
  selectInput(id, NULL, choices = c("Todos os meses" = "todos"), width = width)
}

aba_dashboard <- nav_panel(
  "Dashboard", icon = icon("chart-pie"),
  layout_sidebar(
    sidebar = sidebar(
      width = 260,
      selectInput("dash_mes", "Período", choices = c("Todos os meses" = "todos")),
      checkboxInput("dash_minha_parte",
                    "Contas divididas: considerar só a minha parte", TRUE),
      helpText("Com a opção marcada, a parte da Sara não entra nas suas despesas."),
      helpText("Cada gasto conta no mês de referência: crédito no mês do vencimento da parcela,",
               "débito no mês do pagamento. Em \"Todos os meses\" os cards e gráficos de resumo usam só os meses até o atual.")
    ),
    layout_columns(
      fill = FALSE,
      col_widths = c(3, 3, 3, 3),
      value_box("Saldo", textOutput("vb_saldo"), showcase = icon("wallet"), theme = "primary"),
      value_box("Gastos no Crédito", textOutput("vb_credito"),
                showcase = icon("credit-card"), theme = "danger"),
      value_box("Total de gastos no Le Card", textOutput("vb_ticket"),
                showcase = icon("utensils"),
                theme = value_box_theme(bg = CORES_REF[["Ticket alimentação"]], fg = "#ffffff")),
      value_box("Total de gastos no cartão do papi", textOutput("vb_papi"),
                showcase = icon("credit-card"),
                theme = value_box_theme(bg = CORES_REF[["Cartão do papi"]], fg = "#ffffff"))
    ),
    layout_columns(
      col_widths = c(4, 8),
      card(full_screen = TRUE, card_header("Receita x Despesa"), plotlyOutput("g_rec_desp", height = 300)),
      card(full_screen = TRUE, card_header("Gastos por subcategoria"), plotlyOutput("g_subcat", height = 300))
    ),
    layout_columns(
      col_widths = c(4, 8),
      card(full_screen = TRUE, card_header("Básico x Extras"), plotlyOutput("g_cat", height = 300)),
      card(full_screen = TRUE, card_header("Histórico mensal (todos os meses)"), plotlyOutput("g_hist", height = 300))
    )
  )
)

aba_lancamentos <- nav_panel(
  "Lançamentos", icon = icon("pen-to-square"),
  layout_columns(
    col_widths = c(4, 8),
    card(
      card_header("Novo lançamento"),
      radioButtons("l_tipo", NULL, c("Despesa", "Receita"), inline = TRUE),
      dateInput("l_data", "Data", value = Sys.Date(), format = "dd/mm/yyyy", language = "pt-BR"),
      textInput("l_desc", "Descrição", placeholder = "Ex.: Mercado, Salário, Aluguel"),
      numericInput("l_valor", "Valor (R$) — se parcelado, informe o valor total", value = NA, min = 0, step = 0.01),

      conditionalPanel(
        "input.l_tipo == 'Receita'",
        radioButtons("l_rec_tipo", "Tipo de receita", TIPOS_RECEITA, inline = TRUE)
      ),

      conditionalPanel(
        "input.l_tipo == 'Despesa'",
        selectInput("l_forma", "Forma de pagamento", FORMAS_DESPESA),
        conditionalPanel("input.l_forma == 'Crédito - cartão'",
                         textInput("l_cartao", "Qual cartão?", placeholder = "Ex.: Nubank")),
        conditionalPanel("input.l_forma == 'Crédito - terceiros'",
                         textInput("l_terceiro", "Cartão de quem?", placeholder = "Ex.: Mãe")),
        conditionalPanel(
          "input.l_forma.indexOf('Crédito') === 0",
          numericInput("l_parcelas", "Nº de parcelas", 1, min = 1, max = 48),
          layout_columns(
            col_widths = c(5, 7),
            numericInput("l_venc_dia", "Dia do vencimento", 10, min = 1, max = 31),
            dateInput("l_venc_mes", "1ª parcela vence em", value = Sys.Date(),
                      format = "mm/yyyy", startview = "year", language = "pt-BR")
          )
        ),
        radioButtons("l_cat", "Categoria", names(SUBCATEGORIAS), inline = TRUE),
        selectInput("l_subcat", "Subcategoria", SUBCATEGORIAS[[1]]),
        radioButtons("l_ref", "Gasto só de referência (fora do saldo)?",
                     c("Não" = "nao", REFERENCIAS), inline = TRUE),
        conditionalPanel(
          "input.l_ref == 'nao'",
          checkboxInput("l_dividir", "Dividir com a Sara", FALSE),
          conditionalPanel(
            "input.l_dividir",
            sliderInput("l_pct", "Parte da Sara (%)", 0, 100, 50, step = 5),
            radioButtons("l_grupo_sara", "Entra na conta de", GRUPOS_SARA, inline = TRUE)
          )
        )
      ),

      conditionalPanel(
        "(input.l_tipo == 'Receita' && input.l_rec_tipo == 'Receita fixa') ||
         (input.l_tipo == 'Despesa' && (input.l_forma == 'Conta fixa' || input.l_forma == 'Despesa fixa'))",
        numericInput("l_repetir", "Repetir por quantos meses?", 1, min = 1, max = 60)
      ),

      uiOutput("l_preview"),
      actionButton("l_salvar", "Salvar lançamento", icon = icon("check"), class = "btn-success w-100")
    ),
    card(
      card_header("Lançamentos", seletor_mes("lanc_mes")),
      div(
        class = "d-flex flex-wrap gap-3 align-items-center barra-acoes",
        actionButton("lanc_editar", "Editar selecionado", icon = icon("pen"), class = "btn-outline-primary btn-sm"),
        actionButton("lanc_excluir", "Excluir selecionados", icon = icon("trash"), class = "btn-outline-danger btn-sm"),
        checkboxInput("lanc_excluir_grupo", "Ao excluir, apagar também as demais parcelas/repetições", TRUE),
        downloadButton("bk_lanc", "Exportar CSV", class = "btn-outline-secondary btn-sm ms-auto")
      ),
      DTOutput("tab_lanc")
    )
  )
)

aba_divididas <- nav_panel(
  "Contas divididas", icon = icon("people-arrows"),
  div(class = "d-flex align-items-center gap-2 mb-2",
      tags$strong("Mês:"), seletor_mes("div_mes", width = "220px")),
  layout_columns(
    fill = FALSE,
    value_box("Casa", textOutput("vb_div_casa"), showcase = icon("house"), theme = "primary"),
    value_box("Cartão / demais compras", textOutput("vb_div_outros"), showcase = icon("credit-card"), theme = "info"),
    value_box("Total que a Sara me envia", textOutput("vb_div_total"), showcase = icon("money-bill-transfer"), theme = "success")
  ),
  layout_columns(
    col_widths = c(8, 4),
    div(
      card(card_header(span(icon("house"), " Casa")), DTOutput("tab_div_casa")),
      card(card_header(span(icon("credit-card"), " Cartão / demais compras")), DTOutput("tab_div_outros"))
    ),
    card(
      card_header(span(icon("whatsapp"), " Mensagem para o WhatsApp")),
      verbatimTextOutput("whats_txt"),
      tags$button(class = "btn btn-success w-100", onclick = "copiarTexto('whats_txt', this)",
                  icon("copy"), " Copiar mensagem"),
      helpText("O botão \"Copiar tabela\" acima de cada tabela copia as linhas para colar em planilha ou mensagem.")
    )
  )
)

aba_investimentos <- nav_panel(
  "Investimentos", icon = icon("piggy-bank"),
  layout_columns(
    col_widths = c(4, 8),
    card(
      card_header("Nova movimentação"),
      selectizeInput("i_nome", "Investimento", choices = NULL,
                     options = list(create = TRUE, placeholder = "Ex.: CDB Inter, Tesouro Selic")),
      radioButtons("i_mov", "Movimentação", c("Aporte", "Rendimento", "Resgate"), inline = TRUE),
      conditionalPanel(
        "input.i_mov == 'Rendimento'",
        radioButtons("i_rend_tipo", "Informar rendimento em",
                     c("R$" = "valor", "% sobre o saldo atual" = "pct"), inline = TRUE)
      ),
      numericInput("i_valor", "Valor", value = NA, step = 0.01),
      dateInput("i_data", "Data", value = Sys.Date(), format = "dd/mm/yyyy", language = "pt-BR"),
      textInput("i_obs", "Observação (opcional)"),
      uiOutput("i_info"),
      actionButton("i_salvar", "Salvar movimentação", icon = icon("check"), class = "btn-success w-100")
    ),
    div(
      layout_columns(
        fill = FALSE,
        value_box("Saldo atual", textOutput("vb_inv_saldo"), showcase = icon("sack-dollar"), theme = "primary"),
        value_box("Total aportado", textOutput("vb_inv_aporte"), showcase = icon("arrow-down"), theme = "secondary"),
        value_box("Rendimentos", textOutput("vb_inv_rend"), showcase = icon("seedling"), theme = "success"),
        value_box("Resgatado", textOutput("vb_inv_resg"), showcase = icon("arrow-up"), theme = "info")
      ),
      card(card_header("Resumo por investimento"), DTOutput("tab_inv_resumo")),
      layout_columns(
        col_widths = c(7, 5),
        card(full_screen = TRUE, card_header("Evolução do patrimônio"), plotlyOutput("g_inv_evol", height = 280)),
        card(full_screen = TRUE, card_header("Distribuição do saldo"), plotlyOutput("g_inv_dist", height = 280))
      ),
      card(
        card_header("Movimentações"),
        DTOutput("tab_inv_mov"),
        div(class = "d-flex gap-2 mt-2",
            actionButton("inv_excluir", "Excluir selecionadas", icon = icon("trash"), class = "btn-outline-danger btn-sm"),
            downloadButton("bk_inv", "Exportar CSV", class = "btn-outline-secondary btn-sm ms-auto"))
      )
    )
  )
)

ui_app <- page_navbar(
  title = span(icon("wallet"), " Minhas Finanças"),
  window_title = "Minhas Finanças",
  theme = TEMA_APP,
  navbar_options = navbar_options(bg = "#3f5f7a", theme = "dark"),
  header = tags$head(tags$script(HTML(JS)), tags$style(HTML(CSS))),
  aba_dashboard,
  aba_lancamentos,
  aba_divididas,
  aba_investimentos
)

# Envolve a interface com a tela de login do shinymanager
ui <- secure_app(ui_app, language = "pt-BR")

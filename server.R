# -----------------------------------------------------------------------------
# SERVER
# -----------------------------------------------------------------------------
server <- function(input, output, session) {

  # Verifica login antes de liberar qualquer coisa do app
  res_auth <- secure_server(check_credentials = check_credentials(CREDENCIAIS))

  lanc0 <- carregar_lanc()
  inv0  <- carregar_inv()
  # Se o banco nao respondeu, bloqueia gravacoes para nao apagar os dados salvos
  bloqueado <- is.null(lanc0) || is.null(inv0)
  if (bloqueado) {
    showModal(modalDialog(
      title = "Sem conexão com o banco de dados",
      "Não foi possível carregar os dados do Supabase. Nada do que for lançado agora será salvo. Recarregue a página em alguns instantes.",
      easyClose = FALSE, footer = NULL
    ))
  }
  rv <- reactiveValues(
    lanc = if (is.null(lanc0)) lanc_vazio() else lanc0,
    inv  = if (is.null(inv0)) inv_vazio() else inv0
  )
  pend_excl_lanc <- reactiveVal(NULL)
  pend_excl_inv  <- reactiveVal(NULL)

  # ---------- seletores de mês (sempre atualizados com os meses existentes) ----
  observe({
    m  <- sort(unique(c(rv$lanc$mes, format(Sys.Date(), "%Y-%m"))), decreasing = TRUE)
    ch <- c("Todos os meses" = "todos", setNames(m, mes_label(m)))
    for (id in c("dash_mes", "lanc_mes", "div_mes")) {
      sel <- isolate(input[[id]])
      if (is.null(sel) || !sel %in% ch)
        sel <- if (id == "lanc_mes") "todos" else format(Sys.Date(), "%Y-%m")
      updateSelectInput(session, id, choices = ch, selected = sel)
    }
  })

  # =========================== LANÇAMENTOS ===================================
  observeEvent(input$l_cat, {
    updateSelectInput(session, "l_subcat", choices = SUBCATEGORIAS[[input$l_cat]])
  })

  # sugere automaticamente "Casa" para contas fixas e moradia
  observe({
    req(input$l_forma, input$l_subcat)
    g <- if (input$l_forma == "Conta fixa" || input$l_subcat == "Moradia") "Casa" else "Cartão/demais compras"
    updateRadioButtons(session, "l_grupo_sara", selected = g)
  })

  # ao mudar a data da compra, sugere a 1ª parcela no mês seguinte
  observeEvent(input$l_data, {
    req(length(input$l_data), !is.na(input$l_data))
    updateDateInput(session, "l_venc_mes",
                    value = as.Date(paste0(mes_add(format(as.Date(input$l_data), "%Y-%m"), 1), "-01")))
  })

  output$l_preview <- renderUI({
    v <- input$l_valor
    if (is.null(v) || is.na(v) || v <= 0) return(NULL)
    itens <- list()
    if (input$l_tipo == "Despesa") {
      if (startsWith(input$l_forma, "Crédito")) {
        if (isTRUE(input$l_parcelas > 1))
          itens <- c(itens, list(paste0(input$l_parcelas, "x de ", brl(v / input$l_parcelas))))
        if (isTRUE(input$l_venc_dia >= 1 && input$l_venc_dia <= 31) && length(input$l_venc_mes) && !is.na(input$l_venc_mes))
          itens <- c(itens, list(paste0("1ª parcela vence em ",
                                        format(venc_data(format(as.Date(input$l_venc_mes), "%Y-%m"), input$l_venc_dia), "%d/%m/%Y"))))
      }
      if (!identical(input$l_ref, "nao"))
        itens <- c(itens, list(paste0(input$l_ref, ": só referência, não entra no saldo nem nas contas divididas")))
      else if (isTRUE(input$l_dividir))
        itens <- c(itens, list(paste0("Parte da Sara: ", brl(v * input$l_pct / 100),
                                      " | Minha parte: ", brl(v * (1 - input$l_pct / 100)))))
      if (input$l_forma %in% FORMAS_FIXAS && isTRUE(input$l_repetir > 1))
        itens <- c(itens, list(paste0("Será lançada em ", input$l_repetir, " meses seguidos")))
    } else if (input$l_rec_tipo == "Receita fixa" && isTRUE(input$l_repetir > 1)) {
      itens <- c(itens, list(paste0("Será lançada em ", input$l_repetir, " meses seguidos")))
    }
    if (!length(itens)) return(NULL)
    div(class = "preview-box", lapply(itens, div))
  })

  observeEvent(input$l_salvar, {
    v <- input$l_valor
    if (is.null(v) || is.na(v) || v <= 0) {
      showNotification("Informe um valor maior que zero.", type = "error"); return()
    }
    if (!length(input$l_data) || is.na(input$l_data)) {
      showNotification("Informe a data.", type = "error"); return()
    }
    mes0  <- format(as.Date(input$l_data), "%Y-%m")
    grupo <- novo_id()
    desc  <- trimws(input$l_desc)

    if (input$l_tipo == "Receita") {
      if (desc == "") desc <- input$l_rec_tipo
      n <- if (input$l_rec_tipo == "Receita fixa") max(1, as.integer(input$l_repetir), na.rm = TRUE) else 1
      valores <- rep(v, n)
      meses   <- mes_add(mes0, 0:(n - 1))
      novo <- data.frame(
        id = paste0(grupo, "_", seq_len(n)), grupo = grupo, data = as.Date(input$l_data), mes = meses,
        tipo = "Receita", forma = input$l_rec_tipo, cartao = "", descricao = desc,
        categoria = "Receita", subcategoria = "", valor = valores, parcela = "",
        dividido = FALSE, grupo_sara = "", pct_sara = 0, valor_sara = 0, valor_meu = valores,
        referencia = "", vencimento = as.Date(NA), stringsAsFactors = FALSE
      )
    } else {
      if (desc == "") desc <- input$l_subcat
      forma   <- input$l_forma
      credito <- startsWith(forma, "Crédito")
      if (credito) {
        dia <- as.integer(input$l_venc_dia)
        if (!length(dia) || is.na(dia) || dia < 1 || dia > 31) {
          showNotification("Informe o dia do vencimento (1 a 31).", type = "error"); return()
        }
        if (!length(input$l_venc_mes) || is.na(input$l_venc_mes)) {
          showNotification("Informe o mês da 1ª parcela.", type = "error"); return()
        }
        np <- max(1, as.integer(input$l_parcelas), na.rm = TRUE)
        vp <- floor(v / np * 100) / 100
        valores <- c(rep(vp, np - 1), round(v - vp * (np - 1), 2))
        meses   <- mes_add(format(as.Date(input$l_venc_mes), "%Y-%m"), 0:(np - 1))
        venc    <- venc_data(meses, dia)
        parcela <- if (np > 1) paste0(seq_len(np), "/", np) else ""
      } else {
        nr <- if (forma %in% FORMAS_FIXAS) max(1, as.integer(input$l_repetir), na.rm = TRUE) else 1
        valores <- rep(v, nr)
        meses   <- mes_add(mes0, 0:(nr - 1))
        venc    <- as.Date(NA)
        parcela <- ""
      }
      cartao <- switch(forma,
                       "Crédito - cartão"    = trimws(input$l_cartao),
                       "Crédito - terceiros" = trimws(input$l_terceiro),
                       "")
      ref     <- if (isTRUE(input$l_ref %in% REFERENCIAS)) input$l_ref else ""
      dividir <- isTRUE(input$l_dividir) && ref == ""
      pct     <- if (dividir) input$l_pct else 0
      v_sara  <- round(valores * pct / 100, 2)
      novo <- data.frame(
        id = paste0(grupo, "_", seq_along(valores)), grupo = grupo, data = as.Date(input$l_data), mes = meses,
        tipo = "Despesa", forma = forma, cartao = cartao, descricao = desc,
        categoria = input$l_cat, subcategoria = input$l_subcat, valor = valores, parcela = parcela,
        dividido = dividir, grupo_sara = if (dividir) input$l_grupo_sara else "",
        pct_sara = pct, valor_sara = v_sara, valor_meu = valores - v_sara,
        referencia = ref, vencimento = venc, stringsAsFactors = FALSE
      )
    }

    rv$lanc <- rbind(rv$lanc, novo)
    if (!bloqueado) salvar_lanc(rv$lanc)
    showNotification(paste0("Lançamento salvo (", nrow(novo), " registro(s))."), type = "message")

    updateTextInput(session, "l_desc", value = "")
    updateNumericInput(session, "l_valor", value = NA)
    updateNumericInput(session, "l_parcelas", value = 1)
    updateNumericInput(session, "l_repetir", value = 1)
    updateCheckboxInput(session, "l_dividir", value = FALSE)
    updateRadioButtons(session, "l_ref", selected = "nao")
  })

  lanc_filtrado <- reactive({
    d <- filtra_mes(rv$lanc, input$lanc_mes)
    d[order(d$mes, d$data, decreasing = TRUE), , drop = FALSE]
  })

  output$tab_lanc <- renderDT({
    d <- lanc_filtrado()
    tabela_dt(data.frame(
      "Mês"          = mes_label(d$mes),
      "Data"         = format(d$data, "%d/%m/%Y"),
      "Vencimento"   = ifelse(is.na(d$vencimento), "", format(d$vencimento, "%d/%m/%Y")),
      "Tipo"         = d$tipo,
      "Forma"        = ifelse(d$cartao != "", paste0(d$forma, " (", d$cartao, ")"), d$forma),
      "Descrição"    = d$descricao,
      "Categoria"    = ifelse(d$tipo == "Despesa", paste(d$categoria, "/", d$subcategoria), ""),
      "Parcela"      = d$parcela,
      "Valor"        = d$valor,
      "Parte Sara"   = ifelse(d$dividido, d$valor_sara, NA),
      "Referência"   = d$referencia,
      check.names = FALSE
    ), moeda = c("Valor", "Parte Sara"), selecao = "multiple", n = 15)
  })

  observeEvent(input$lanc_excluir, {
    sel <- input$tab_lanc_rows_selected
    if (!length(sel)) { showNotification("Selecione linhas na tabela.", type = "warning"); return() }
    d   <- lanc_filtrado()
    ids <- d$id[sel]
    if (isTRUE(input$lanc_excluir_grupo)) ids <- rv$lanc$id[rv$lanc$grupo %in% d$grupo[sel]]
    pend_excl_lanc(ids)
    showModal(modalDialog(
      title = "Confirmar exclusão",
      paste0("Excluir ", length(ids), " registro(s)? Essa ação não pode ser desfeita."),
      footer = tagList(modalButton("Cancelar"),
                       actionButton("lanc_conf_excl", "Excluir", class = "btn-danger"))
    ))
  })
  observeEvent(input$lanc_conf_excl, {
    rv$lanc <- rv$lanc[!rv$lanc$id %in% pend_excl_lanc(), , drop = FALSE]
    if (!bloqueado) salvar_lanc(rv$lanc)
    removeModal()
    showNotification("Registros excluídos.", type = "message")
  })

  # ---------- edição de um lançamento ----------
  edit_id <- reactiveVal(NULL)

  observeEvent(input$lanc_editar, {
    sel <- input$tab_lanc_rows_selected
    if (length(sel) != 1) {
      showNotification("Selecione uma única linha na tabela para editar.", type = "warning"); return()
    }
    r <- lanc_filtrado()[sel, ]
    edit_id(r$id)
    n_grupo <- sum(rv$lanc$grupo == r$grupo)
    despesa <- r$tipo == "Despesa"
    cat0    <- if (r$categoria %in% names(SUBCATEGORIAS)) r$categoria else "Básico"

    showModal(modalDialog(
      title = paste("Editar", tolower(r$tipo)), easyClose = TRUE,
      layout_columns(
        col_widths = c(6, 6),
        dateInput("e_data", "Data", value = r$data, format = "dd/mm/yyyy", language = "pt-BR"),
        dateInput("e_mes", "Mês de referência", value = as.Date(paste0(r$mes, "-01")),
                  format = "mm/yyyy", startview = "year", language = "pt-BR")
      ),
      textInput("e_desc", "Descrição", r$descricao),
      numericInput("e_valor",
                   if (nzchar(r$parcela)) paste0("Valor desta parcela (", r$parcela, ")") else "Valor (R$)",
                   r$valor, min = 0, step = 0.01),
      if (!despesa) radioButtons("e_rec_tipo", "Tipo de receita", TIPOS_RECEITA, selected = r$forma, inline = TRUE),
      if (despesa) tagList(
        selectInput("e_forma", "Forma de pagamento", FORMAS_DESPESA, selected = r$forma),
        conditionalPanel("input.e_forma.indexOf('Crédito') === 0",
                         textInput("e_cartao", "Cartão / de quem é o cartão", r$cartao),
                         numericInput("e_venc_dia", "Dia do vencimento",
                                      if (is.na(r$vencimento)) 10 else as.integer(format(r$vencimento, "%d")),
                                      min = 1, max = 31)),
        radioButtons("e_cat", "Categoria", names(SUBCATEGORIAS), selected = cat0, inline = TRUE),
        selectInput("e_subcat", "Subcategoria", SUBCATEGORIAS[[cat0]], selected = r$subcategoria),
        radioButtons("e_ref", "Gasto só de referência (fora do saldo)?", c("Não" = "nao", REFERENCIAS),
                     selected = if (r$referencia %in% REFERENCIAS) r$referencia else "nao", inline = TRUE),
        conditionalPanel(
          "input.e_ref == 'nao'",
          checkboxInput("e_dividir", "Dividir com a Sara", r$dividido),
          conditionalPanel(
            "input.e_dividir",
            sliderInput("e_pct", "Parte da Sara (%)", 0, 100, if (r$dividido) r$pct_sara else 50, step = 5),
            radioButtons("e_grupo_sara", "Entra na conta de", GRUPOS_SARA,
                         selected = if (r$grupo_sara %in% GRUPOS_SARA) r$grupo_sara else GRUPOS_SARA[2],
                         inline = TRUE)
          )
        )
      ),
      if (n_grupo > 1)
        checkboxInput("e_grupo", paste0("Aplicar também às outras ", n_grupo - 1,
                                        " parcelas/repetições (data e mês mudam só nesta linha)"), FALSE),
      footer = tagList(modalButton("Cancelar"),
                       actionButton("e_salvar", "Salvar alterações", icon = icon("check"), class = "btn-primary"))
    ))
  })

  observeEvent(input$e_cat, {
    ch  <- SUBCATEGORIAS[[input$e_cat]]
    atual <- isolate(input$e_subcat)
    updateSelectInput(session, "e_subcat", choices = ch,
                      selected = if (isTRUE(atual %in% ch)) atual else ch[1])
  })

  observeEvent(input$e_salvar, {
    req(edit_id())
    d <- rv$lanc
    i <- which(d$id == edit_id())
    if (!length(i)) { removeModal(); return() }
    v <- input$e_valor
    if (is.null(v) || is.na(v) || v <= 0) {
      showNotification("Informe um valor maior que zero.", type = "error"); return()
    }
    alvo <- if (isTRUE(input$e_grupo)) which(d$grupo == d$grupo[i]) else i

    desc <- trimws(input$e_desc)
    if (nzchar(desc)) d$descricao[alvo] <- desc
    d$valor[alvo] <- v
    if (d$tipo[i] == "Receita") {
      d$forma[alvo] <- input$e_rec_tipo
    } else {
      d$forma[alvo]        <- input$e_forma
      d$cartao[alvo]       <- if (startsWith(input$e_forma, "Crédito")) trimws(input$e_cartao) else ""
      d$categoria[alvo]    <- input$e_cat
      d$subcategoria[alvo] <- input$e_subcat
      ref     <- if (isTRUE(input$e_ref %in% REFERENCIAS)) input$e_ref else ""
      d$referencia[alvo] <- ref
      dividir <- isTRUE(input$e_dividir) && ref == ""
      d$dividido[alvo]   <- dividir
      d$pct_sara[alvo]   <- if (dividir) input$e_pct else 0
      d$grupo_sara[alvo] <- if (dividir) input$e_grupo_sara else ""
    }
    d$valor_sara[alvo] <- round(d$valor[alvo] * d$pct_sara[alvo] / 100, 2)
    d$valor_meu[alvo]  <- d$valor[alvo] - d$valor_sara[alvo]
    if (length(input$e_data) && !is.na(input$e_data)) d$data[i] <- as.Date(input$e_data)
    if (length(input$e_mes) && !is.na(input$e_mes)) {
      d$mes[i] <- format(as.Date(input$e_mes), "%Y-%m")
      if (!is.na(d$vencimento[i]))
        d$vencimento[i] <- venc_data(d$mes[i], format(d$vencimento[i], "%d"))
    }
    if (startsWith(d$forma[i], "Crédito") && length(input$e_venc_dia) && isTRUE(input$e_venc_dia >= 1 && input$e_venc_dia <= 31)) {
      alvo_c <- alvo[startsWith(d$forma[alvo], "Crédito")]
      d$vencimento[alvo_c] <- venc_data(d$mes[alvo_c], input$e_venc_dia)
    } else if (!startsWith(d$forma[i], "Crédito")) {
      d$vencimento[alvo] <- as.Date(NA)
    }

    rv$lanc <- d
    if (!bloqueado) salvar_lanc(rv$lanc)
    removeModal()
    showNotification(paste0("Lançamento atualizado (", length(alvo), " registro(s))."), type = "message")
  })

  exportar_csv <- function(df, arquivo) {
    con <- file(arquivo, open = "w", encoding = "UTF-8")
    on.exit(close(con))
    writeChar("﻿", con, eos = NULL)  # BOM para o Excel reconhecer acentos
    write.csv2(df, con, row.names = FALSE)
  }
  output$bk_lanc <- downloadHandler(
    filename = function() paste0("lancamentos_", Sys.Date(), ".csv"),
    content  = function(file) exportar_csv(rv$lanc, file)
  )

  # ============================ DASHBOARD ====================================
  valor_dash <- function(d) if (isTRUE(input$dash_minha_parte)) d$valor_meu else d$valor
  # só o que entra na conta oficial (sem ticket alimentação e cartão do papi)
  oficial <- function(d) d[d$referencia == "", , drop = FALSE]

  dash <- reactive({
    d <- oficial(filtra_mes(rv$lanc, input$dash_mes, ate_hoje = TRUE))
    d$v <- valor_dash(d)
    d
  })

  totais <- reactive({
    d <- dash()
    rec  <- sum(d$v[d$tipo == "Receita"])
    desp <- sum(d$v[d$tipo == "Despesa"])
    cred <- sum(d$v[d$tipo == "Despesa" & startsWith(d$forma, "Crédito")])
    list(rec = rec, desp = desp, saldo = rec - desp, cred = cred,
         sara = sum(d$valor_sara[d$tipo == "Despesa"]))
  })

  output$vb_rec   <- renderText(brl(totais()$rec))
  output$vb_desp  <- renderText(brl(totais()$desp))
  output$vb_saldo <- renderText(brl(totais()$saldo))
  output$vb_credito <- renderText(brl(totais()$cred))
  output$vb_sara  <- renderText(brl(totais()$sara))

  output$g_rec_desp <- renderPlotly({
    t <- totais()
    validate(need(t$rec + t$desp > 0, "Sem lançamentos no período."))
    plot_ly(x = c("Receitas", "Despesas"), y = c(t$rec, t$desp), type = "bar",
            marker = list(color = c(COR_REC, COR_DESP)),
            text = brl(c(t$rec, t$desp)), textposition = "auto",
            hoverinfo = "x+text") |>
      layout_plot(xaxis = list(title = "", categoryorder = "array",
                               categoryarray = c("Receitas", "Despesas")),
                  yaxis = list(title = "", tickprefix = "R$ "))
  })

  output$g_subcat <- renderPlotly({
    d <- dash(); d <- d[d$tipo == "Despesa", , drop = FALSE]
    validate(need(nrow(d) > 0, "Sem despesas no período."))
    ag <- aggregate(v ~ categoria + subcategoria, d, sum)
    ag <- ag[order(ag$v), ]
    cores <- unname(CORES_SUBCAT[ag$subcategoria])
    cores[is.na(cores)] <- "#a8a2ad"
    plot_ly(ag, x = ~v, y = ~subcategoria, type = "bar", orientation = "h",
            marker = list(color = cores),
            text = ~brl(v), textposition = "auto",
            customdata = ~categoria,
            hovertemplate = "%{y} (%{customdata}): %{text}<extra></extra>") |>
      layout_plot(showlegend = FALSE,
                  xaxis = list(title = "", tickprefix = "R$ "),
                  yaxis = list(title = "", categoryorder = "array", categoryarray = ag$subcategoria))
  })

  output$g_cat <- renderPlotly({
    d <- dash(); d <- d[d$tipo == "Despesa", , drop = FALSE]
    validate(need(nrow(d) > 0, "Sem despesas no período."))
    ag <- aggregate(v ~ categoria, d, sum)
    plot_ly(ag, labels = ~categoria, values = ~v, type = "pie", hole = 0.55,
            marker = list(colors = unname(c("Básico" = COR_BAS, "Extras" = COR_EXT)[ag$categoria])),
            text = ~brl(v), textinfo = "label+percent",
            hovertemplate = "%{label}: %{text}<extra></extra>", sort = FALSE) |>
      layout_plot()
  })

  # ---------- gastos só de referência (fora do saldo) ----------
  ref_dash <- reactive({
    d <- filtra_mes(rv$lanc, input$dash_mes, ate_hoje = TRUE)
    d[d$referencia != "", , drop = FALSE]
  })
  output$vb_ticket <- renderText(brl(sum(ref_dash()$valor[ref_dash()$referencia == "Ticket alimentação"])))
  output$vb_papi   <- renderText(brl(sum(ref_dash()$valor[ref_dash()$referencia == "Cartão do papi"])))

  output$g_hist <- renderPlotly({
    d <- oficial(filtra_mes(rv$lanc, "todos", ate_hoje = TRUE))
    validate(need(nrow(d) > 0, "Sem lançamentos ainda."))
    v     <- valor_dash(d)
    meses <- sort(unique(d$mes))
    rec   <- vapply(meses, function(m) sum(v[d$mes == m & d$tipo == "Receita"]), numeric(1))
    desp  <- vapply(meses, function(m) sum(v[d$mes == m & d$tipo == "Despesa"]), numeric(1))
    lab   <- mes_label(meses)
    plot_ly(x = lab, y = rec, type = "scatter", mode = "lines+markers", name = "Receitas",
            line = list(color = COR_REC, width = 3), marker = list(color = COR_REC, size = 7),
            text = brl(rec), hoverinfo = "x+text+name") |>
      add_trace(y = desp, name = "Despesas",
                line = list(color = COR_DESP, width = 3), marker = list(color = COR_DESP, size = 7),
                text = brl(desp)) |>
      add_trace(y = rec - desp, name = "Saldo",
                line = list(color = COR_SALDO, width = 2, dash = "dash"),
                marker = list(color = COR_SALDO, size = 6),
                text = brl(rec - desp)) |>
      layout_plot(xaxis = list(title = "", categoryorder = "array", categoryarray = lab),
                  yaxis = list(title = "", tickprefix = "R$ "))
  })

  # ========================= CONTAS DIVIDIDAS ================================
  div_dados <- reactive({
    d <- filtra_mes(rv$lanc, input$div_mes)
    d <- d[d$tipo == "Despesa" & d$dividido & d$referencia == "", , drop = FALSE]
    d[order(d$mes, d$data), , drop = FALSE]
  })
  div_casa   <- reactive({ d <- div_dados(); d[d$grupo_sara == "Casa", , drop = FALSE] })
  div_outros <- reactive({ d <- div_dados(); d[d$grupo_sara != "Casa", , drop = FALSE] })

  output$vb_div_casa   <- renderText(brl(sum(div_casa()$valor_sara)))
  output$vb_div_outros <- renderText(brl(sum(div_outros()$valor_sara)))
  output$vb_div_total  <- renderText(brl(sum(div_dados()$valor_sara)))

  tabela_div <- function(d) {
    tabela_dt(data.frame(
      "Mês"         = mes_label(d$mes),
      "Data"        = format(d$data, "%d/%m/%Y"),
      "Descrição"   = d$descricao,
      "Subcategoria" = d$subcategoria,
      "Forma"       = ifelse(d$cartao != "", paste0(d$forma, " (", d$cartao, ")"), d$forma),
      "Parcela"     = d$parcela,
      "Valor total" = d$valor,
      "% Sara"      = if (nrow(d)) paste0(d$pct_sara, "%") else character(0),
      "Valor Sara"  = d$valor_sara,
      check.names = FALSE
    ), moeda = c("Valor total", "Valor Sara"), botoes = TRUE)
  }
  output$tab_div_casa   <- renderDT(tabela_div(div_casa()))
  output$tab_div_outros <- renderDT(tabela_div(div_outros()))

  output$whats_txt <- renderText({
    m     <- input$div_mes
    todos <- is.null(m) || m == "todos"
    periodo <- if (todos) "todos os meses" else mes_label(m)
    linhas <- function(x) {
      if (!nrow(x)) return("_nada neste período_")
      paste0("• ", x$descricao,
             ifelse(x$parcela != "", paste0(" (", x$parcela, ")"), ""),
             if (todos) paste0(" [", mes_label(x$mes), "]") else "",
             ": ", brl(x$valor_sara))
    }
    casa <- div_casa(); outros <- div_outros()
    paste(c(
      paste0("*Contas divididas – ", periodo, "*"),
      "",
      "\U0001F3E0 *Casa*",
      linhas(casa),
      paste0("Subtotal: *", brl(sum(casa$valor_sara)), "*"),
      "",
      "\U0001F4B3 *Cartão / demais compras*",
      linhas(outros),
      paste0("Subtotal: *", brl(sum(outros$valor_sara)), "*"),
      "",
      paste0("\U0001F4B0 *Total a me enviar: ", brl(sum(casa$valor_sara) + sum(outros$valor_sara)), "*")
    ), collapse = "\n")
  })

  # ========================== INVESTIMENTOS ==================================
  observe({
    nomes <- sort(unique(rv$inv$investimento))
    updateSelectizeInput(session, "i_nome", choices = nomes,
                         selected = isolate(input$i_nome),
                         options = list(create = TRUE, placeholder = "Ex.: CDB Inter, Tesouro Selic"))
  })

  saldo_de <- function(nome) {
    d <- rv$inv[rv$inv$investimento == nome, , drop = FALSE]
    sum(ifelse(d$movimento == "Resgate", -d$valor, d$valor))
  }

  output$i_info <- renderUI({
    req(input$i_nome)
    s <- saldo_de(input$i_nome)
    extra <- NULL
    v <- input$i_valor
    if (input$i_mov == "Rendimento" && input$i_rend_tipo == "pct" && isTRUE(!is.na(v)))
      extra <- div(paste0("Rendimento calculado: ", brl(s * v / 100)))
    div(class = "preview-box", div(paste0("Saldo atual de ", input$i_nome, ": ", brl(s))), extra)
  })

  observeEvent(input$i_salvar, {
    nome <- trimws(input$i_nome)
    v    <- input$i_valor
    if (is.null(nome) || nome == "") { showNotification("Informe o investimento.", type = "error"); return() }
    if (is.null(v) || is.na(v))      { showNotification("Informe o valor.", type = "error"); return() }
    if (!length(input$i_data) || is.na(input$i_data)) {
      showNotification("Informe a data.", type = "error"); return()
    }
    saldo <- saldo_de(nome)
    mov   <- input$i_mov
    if (mov == "Rendimento" && input$i_rend_tipo == "pct") v <- round(saldo * v / 100, 2)
    if (mov != "Rendimento" && v <= 0) { showNotification("O valor deve ser maior que zero.", type = "error"); return() }
    if (mov == "Rendimento" && v == 0) { showNotification("Rendimento igual a zero.", type = "error"); return() }
    if (mov == "Resgate" && v > saldo + 1e-9) {
      showNotification(paste0("Resgate maior que o saldo disponível (", brl(saldo), ")."), type = "error"); return()
    }
    novo <- data.frame(id = novo_id(), data = as.Date(input$i_data), investimento = nome,
                       movimento = mov, valor = v, obs = trimws(input$i_obs),
                       stringsAsFactors = FALSE)
    rv$inv <- rbind(rv$inv, novo)
    if (!bloqueado) salvar_inv(rv$inv)
    showNotification(paste0(mov, " de ", brl(v), " registrado em ", nome, "."), type = "message")
    updateNumericInput(session, "i_valor", value = NA)
    updateTextInput(session, "i_obs", value = "")
  })

  resumo_inv <- reactive({
    d <- rv$inv
    if (!nrow(d)) return(NULL)
    nomes <- sort(unique(d$investimento))
    soma  <- function(n, mv) sum(d$valor[d$investimento == n & d$movimento == mv])
    ap <- vapply(nomes, soma, numeric(1), mv = "Aporte")
    re <- vapply(nomes, soma, numeric(1), mv = "Rendimento")
    rg <- vapply(nomes, soma, numeric(1), mv = "Resgate")
    data.frame(Investimento = nomes, Aportes = ap, Rendimentos = re, Resgates = rg,
               Saldo = ap + re - rg,
               "Rentabilidade" = ifelse(ap > 0, re / ap, NA),
               check.names = FALSE, row.names = NULL)
  })

  output$vb_inv_saldo  <- renderText(brl(sum(resumo_inv()$Saldo)))
  output$vb_inv_aporte <- renderText(brl(sum(resumo_inv()$Aportes)))
  output$vb_inv_rend   <- renderText(brl(sum(resumo_inv()$Rendimentos)))
  output$vb_inv_resg   <- renderText(brl(sum(resumo_inv()$Resgates)))

  output$tab_inv_resumo <- renderDT({
    r <- resumo_inv()
    if (is.null(r)) r <- data.frame(Investimento = character(), Aportes = numeric(),
                                    Rendimentos = numeric(), Resgates = numeric(),
                                    Saldo = numeric(), Rentabilidade = numeric())
    tabela_dt(r, moeda = c("Aportes", "Rendimentos", "Resgates", "Saldo")) |>
      formatPercentage("Rentabilidade", 2, mark = ".", dec.mark = ",")
  })

  output$g_inv_evol <- renderPlotly({
    d <- rv$inv
    validate(need(nrow(d) > 0, "Nenhuma movimentação ainda."))
    d$mes <- format(d$data, "%Y-%m")
    d$sv  <- ifelse(d$movimento == "Resgate", -d$valor, d$valor)
    primeiro <- min(d$mes); ultimo <- max(d$mes)
    n_meses  <- (as.integer(substr(ultimo, 1, 4)) - as.integer(substr(primeiro, 1, 4))) * 12 +
                as.integer(substr(ultimo, 6, 7)) - as.integer(substr(primeiro, 6, 7))
    meses <- mes_add(primeiro, 0:n_meses)
    lab   <- mes_label(meses)
    nomes <- sort(unique(d$investimento))
    p <- plot_ly()
    for (i in seq_along(nomes)) {
      di  <- d[d$investimento == nomes[i], ]
      acc <- cumsum(vapply(meses, function(m) sum(di$sv[di$mes == m]), numeric(1)))
      p <- add_trace(p, x = lab, y = acc, type = "scatter", mode = "lines", stackgroup = "um",
                     name = nomes[i], line = list(color = PALETA_INV[(i - 1) %% length(PALETA_INV) + 1]),
                     text = brl(acc), hoverinfo = "x+name+text")
    }
    layout_plot(p, xaxis = list(title = "", categoryorder = "array", categoryarray = lab),
                yaxis = list(title = "", tickprefix = "R$ "))
  })

  output$g_inv_dist <- renderPlotly({
    r <- resumo_inv()
    validate(need(!is.null(r) && any(r$Saldo > 0), "Sem saldo investido."))
    r <- r[r$Saldo > 0, ]
    cores <- PALETA_INV[(match(r$Investimento, sort(unique(rv$inv$investimento))) - 1) %% length(PALETA_INV) + 1]
    plot_ly(r, labels = ~Investimento, values = ~Saldo, type = "pie", hole = 0.55,
            marker = list(colors = cores), text = ~brl(Saldo), textinfo = "percent",
            hovertemplate = "%{label}: %{text}<extra></extra>", sort = FALSE) |>
      layout_plot()
  })

  inv_ordenado <- reactive({
    d <- rv$inv
    d[order(d$data, decreasing = TRUE), , drop = FALSE]
  })

  output$tab_inv_mov <- renderDT({
    d <- inv_ordenado()
    tabela_dt(data.frame(
      "Data" = format(d$data, "%d/%m/%Y"), "Investimento" = d$investimento,
      "Movimentação" = d$movimento, "Valor" = d$valor, "Observação" = d$obs,
      check.names = FALSE
    ), moeda = "Valor", selecao = "multiple")
  })

  observeEvent(input$inv_excluir, {
    sel <- input$tab_inv_mov_rows_selected
    if (!length(sel)) { showNotification("Selecione linhas na tabela.", type = "warning"); return() }
    pend_excl_inv(inv_ordenado()$id[sel])
    showModal(modalDialog(
      title = "Confirmar exclusão",
      paste0("Excluir ", length(sel), " movimentação(ões)? Essa ação não pode ser desfeita."),
      footer = tagList(modalButton("Cancelar"),
                       actionButton("inv_conf_excl", "Excluir", class = "btn-danger"))
    ))
  })
  observeEvent(input$inv_conf_excl, {
    rv$inv <- rv$inv[!rv$inv$id %in% pend_excl_inv(), , drop = FALSE]
    if (!bloqueado) salvar_inv(rv$inv)
    removeModal()
    showNotification("Movimentações excluídas.", type = "message")
  })

  output$bk_inv <- downloadHandler(
    filename = function() paste0("investimentos_", Sys.Date(), ".csv"),
    content  = function(file) exportar_csv(rv$inv, file)
  )
}

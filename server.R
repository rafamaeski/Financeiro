## SERVER ##########################################
server <- function(input, output, session) {

  # Verifica login antes de liberar qualquer coisa do app
  res_auth <- secure_server(check_credentials = check_credentials(CREDENCIAIS))

  rv <- reactiveValues(df = carregar_dados(), fixos = carregar_fixos(),
                        investimentos = carregar_investimentos())

  editando_id       <- reactiveVal(NULL)
  editando_fixo_id  <- reactiveVal(NULL)
  editando_invest_id <- reactiveVal(NULL)

  # Importação de OFX e XLSX. Os dados são normalizados para as colunas
  # existentes em lancamentos; nenhuma coluna do Supabase é renomeada.
  planilha_importacao <- reactiveVal(NULL)
  previa_importacao <- reactiveVal(NULL)
  linhas_ignoradas_importacao <- reactiveVal(0L)

  normalizar_texto_importacao <- function(x) {
    x <- iconv(as.character(x), from="", to="ASCII//TRANSLIT")
    x[is.na(x)] <- ""
    toupper(gsub("[^A-Z0-9]", "", x))
  }

  filtrar_linhas_extrato <- function(descricao) {
    descricao_norm <- normalizar_texto_importacao(descricao)
    ignorar <- grepl("SALDO", descricao_norm) | grepl("BBRENDEFACIL|RENDEFACIL", descricao_norm)
    ignorar[is.na(ignorar)] <- FALSE
    list(manter = !ignorar, ignoradas = sum(ignorar))
  }

  parsear_data_importacao <- function(x) {
    if (inherits(x, "Date")) return(as.Date(x))
    if (inherits(x, c("POSIXct", "POSIXlt"))) return(as.Date(x))
    if (is.numeric(x)) return(as.Date(x, origin="1899-12-30"))
    x <- trimws(as.character(x))
    x <- sub("[ T].*$", "", x)
    out <- as.Date(rep(NA_character_, length(x)))
    for (fmt in c("%d/%m/%Y", "%d-%m-%Y", "%Y-%m-%d", "%d/%m/%y", "%d-%m-%y", "%Y%m%d")) {
      pendente <- is.na(out) & !is.na(x) & nzchar(x)
      if (!any(pendente)) break
      out[pendente] <- as.Date(x[pendente], format=fmt)
    }
    out
  }

  parsear_valor_importacao <- function(x) {
    if (is.numeric(x)) return(as.numeric(x))
    vapply(as.character(x), function(valor) {
      if (is.na(valor) || !nzchar(trimws(valor))) return(NA_real_)
      s <- trimws(gsub("\u00a0", " ", valor, fixed=TRUE))
      negativo <- grepl("^\\s*-|-$|^\\(.*\\)$", s)
      s <- gsub("[^0-9,.]", "", s)
      if (!nzchar(s)) return(NA_real_)
      if (grepl(",", s, fixed=TRUE) && grepl("\\.", s)) {
        if (regexpr(",[^,]*$", s)[1] > regexpr("\\.[^.]*$", s)[1]) {
          s <- gsub("\\.", "", s)
          s <- sub(",", ".", s, fixed=TRUE)
        } else {
          s <- gsub(",", "", s, fixed=TRUE)
        }
      } else if (grepl(",", s, fixed=TRUE)) {
        s <- sub(",", ".", s, fixed=TRUE)
      }
      n <- suppressWarnings(as.numeric(s))
      if (is.na(n)) return(NA_real_)
      if (negativo) -abs(n) else n
    }, numeric(1))
  }

  preparar_previa_importacao <- function(data, descricao, valor, tipo_origem=NULL,
                                          fonte="importado_xlsx", ids_origem=NULL) {
    data <- parsear_data_importacao(data)
    descricao <- trimws(as.character(descricao))
    valor <- parsear_valor_importacao(valor)
    n <- max(length(data), length(descricao), length(valor))
    data <- rep(data, length.out=n)
    descricao <- rep(descricao, length.out=n)
    valor <- rep(valor, length.out=n)
    tipo_origem <- if (is.null(tipo_origem)) rep("", n) else rep(as.character(tipo_origem), length.out=n)
    ids_origem <- if (is.null(ids_origem)) rep("", n) else rep(as.character(ids_origem), length.out=n)

    tipo_norm <- normalizar_texto_importacao(tipo_origem)
    renda <- valor > 0
    renda[is.na(renda)] <- FALSE
    renda[grepl("ENTRADA|RECEITA|DEPOSITO|SALARIO|RECEBIMENTO|ESTORNO", tipo_norm)] <- TRUE
    renda[grepl("DEBITO|DESPESA|SAIDA|PAGAMENTO|COMPRA|SAQUE|TARIFA", tipo_norm)] <- FALSE
    tipo_gasto <- if (is.null(input$import_tipo_despesa)) "Debito" else input$import_tipo_despesa
    tipo <- ifelse(renda, "Receita Eventual", tipo_gasto)
    categoria <- ifelse(renda, "-", "Extras")
    subcategoria <- ifelse(renda, "Receita", "Outros")
    origem <- rep(fonte, n)
    tem_id <- !is.na(ids_origem) & nzchar(ids_origem)
    origem[tem_id & fonte == "OFX"] <- paste0("OFXID:", ids_origem[tem_id & fonte == "OFX"])
    if (fonte == "OFX") origem[!tem_id] <- "importado_ofx"

    out <- data.frame(
      data=data, descricao=descricao, tipo=tipo, categoria=categoria,
      subcategoria=subcategoria, valor=abs(valor), cartao="-", vencimento=data,
      origem=origem, divisao=0, valido=!is.na(data) & !is.na(valor) & !is.na(descricao) & nzchar(descricao),
      duplicado=FALSE, status="Pronto", stringsAsFactors=FALSE
    )
    out$status[!out$valido] <- "Revisar data, descrição ou valor"

    chave <- function(df) {
      desc <- normalizar_texto_importacao(df$descricao)
      classe <- ifelse(df$tipo %in% receitas, "RECEITA", "GASTO")
      paste(format(as.Date(df$data), "%Y-%m-%d"), desc, sprintf("%.2f", abs(df$valor)), classe, sep="|")
    }
    existentes <- rv$df
    chaves_existentes <- if (nrow(existentes)) chave(existentes) else character()
    chaves_novas <- rep(NA_character_, n)
    if (any(out$valido)) chaves_novas[out$valido] <- chave(out[out$valido, , drop=FALSE])
    id_existente <- if (nrow(existentes)) out$origem %in% existentes$origem & grepl("^OFXID:", out$origem) else rep(FALSE, n)
    out$duplicado <- out$valido & (id_existente | chaves_novas %in% chaves_existentes | duplicated(chaves_novas) & !is.na(chaves_novas))
    out$status[out$duplicado] <- "Possível duplicata"
    out
  }

  ler_ofx_importacao <- function(caminho) {
    linhas <- readLines(caminho, warn=FALSE, encoding="UTF-8")
    texto <- paste(linhas, collapse="\n")
    blocos <- regmatches(texto, gregexpr("(?is)<STMTTRN>(.*?)(?=<STMTTRN>|</BANKTRANLIST>|</STMTTRN>|$)", texto, perl=TRUE))[[1]]
    if (!length(blocos) || identical(blocos, character(0))) stop("Não encontrei transações STMTTRN no OFX.")
    campo <- function(bloco, nome) {
      m <- regmatches(bloco, regexec(paste0("(?is)<", nome, ">\\s*([^<\\r\\n]+)"), bloco, perl=TRUE))[[1]]
      if (length(m) < 2) "" else trimws(m[2])
    }
    datas <- vapply(blocos, campo, character(1), nome="DTPOSTED")
    valores <- vapply(blocos, campo, character(1), nome="TRNAMT")
    nomes <- vapply(blocos, campo, character(1), nome="NAME")
    memos <- vapply(blocos, campo, character(1), nome="MEMO")
    fitids <- vapply(blocos, campo, character(1), nome="FITID")
    tipos <- vapply(blocos, campo, character(1), nome="TRNTYPE")
    descricoes <- vapply(seq_along(blocos), function(i) {
      partes <- unique(Filter(nzchar, c(nomes[i], memos[i])))
      paste(partes, collapse=" — ")
    }, character(1))
    filtro <- filtrar_linhas_extrato(descricoes)
    linhas_ignoradas_importacao(filtro$ignoradas)
    blocos <- blocos[filtro$manter]
    datas <- datas[filtro$manter]
    valores <- valores[filtro$manter]
    descricoes <- descricoes[filtro$manter]
    fitids <- fitids[filtro$manter]
    tipos <- tipos[filtro$manter]
    if (!length(blocos)) return(data.frame())
    data_fmt <- substr(gsub("[^0-9]", "", datas), 1, 8)
    data_fmt <- ifelse(nchar(data_fmt) == 8, paste0(substr(data_fmt,1,4), "-", substr(data_fmt,5,6), "-", substr(data_fmt,7,8)), NA_character_)
    conta <- regmatches(texto, regexec("(?is)<ACCTID>\\s*([^<\\r\\n]+)", texto, perl=TRUE))[[1]]
    conta <- if (length(conta) >= 2) trimws(conta[2]) else "conta"
    ids <- vapply(fitids, function(fitid) {
      if (!nzchar(fitid)) "" else digest::digest(paste(conta, fitid, sep=":"), algo="xxhash64", serialize=FALSE)
    }, character(1))
    preparar_previa_importacao(data_fmt, descricoes, valores, tipos, fonte="OFX", ids_origem=ids)
  }

  output$xlsx_mapeamento <- renderUI({
    x <- planilha_importacao()
    if (is.null(x) || !ncol(x)) return(NULL)
    nomes <- names(x)
    nomes_norm <- normalizar_texto_importacao(nomes)
    achar <- function(padrao, fallback=1L) {
      i <- grep(padrao, nomes_norm, ignore.case=TRUE)
      if (length(i)) nomes[i[1]] else nomes[min(fallback, length(nomes))]
    }
    opcionais <- c("(nenhuma)"="__none__", stats::setNames(nomes, nomes))
    detalhe <- grep("detalhe|memo|complement|documento", nomes_norm, ignore.case=TRUE)
    tipo <- grep("tipo|natureza|operacao", nomes_norm, ignore.case=TRUE)
    tagList(
      h4("Colunas da planilha"),
      p(class="text-muted", "A primeira aba foi lida. Confirme quais colunas correspondem a cada campo."),
      fluidRow(
        column(3, selectInput("xlsx_col_data", "Data", choices=nomes, selected=achar("data|date"))),
        column(3, selectInput("xlsx_col_descricao", "Descrição", choices=nomes, selected=achar("lancamento|descri|historico|description|memo|nome"))),
        column(3, selectInput("xlsx_col_valor", "Valor", choices=nomes, selected=achar("valor|amount|value"))),
        column(3, selectInput("xlsx_col_tipo", "Tipo (opcional)", choices=opcionais,
                              selected=if(length(tipo)) nomes[tipo[1]] else "__none__"))
      ),
      fluidRow(
        column(4, selectInput("xlsx_col_detalhe", "Descrição adicional (opcional)", choices=opcionais,
                              selected=if(length(detalhe)) nomes[detalhe[1]] else "__none__")),
        column(4, br(), actionButton("processar_xlsx", "Gerar prévia", class="btn-primary"))
      )
    )
  })

  output$import_subcategoria_ui <- renderUI({
    req(input$import_categoria)
    opcoes <- if (input$import_categoria == "Básicos") SUBCATEGORIAS[1:4] else SUBCATEGORIAS[-c(1:4)]
    selectInput("import_subcategoria", "Subcategoria dos itens selecionados", choices=opcoes, selected=if(input$import_categoria == "Extras") "Outros" else "Moradia")
  })

  observeEvent(input$arquivo_extrato, {
    req(input$arquivo_extrato$datapath)
    previa_importacao(NULL)
    planilha_importacao(NULL)
    linhas_ignoradas_importacao(0L)
    ext <- tolower(tools::file_ext(input$arquivo_extrato$name))
    tryCatch({
      if (ext == "ofx") {
        previa_importacao(ler_ofx_importacao(input$arquivo_extrato$datapath))
      } else if (ext == "xlsx") {
        planilha_importacao(as.data.frame(readxl::read_excel(input$arquivo_extrato$datapath, .name_repair="unique")))
      } else {
        stop("Formato não suportado. Envie um arquivo OFX ou XLSX.")
      }
    }, error=function(e) showNotification(conditionMessage(e), type="error", duration=NULL))
  }, ignoreInit=TRUE)

  observeEvent(input$processar_xlsx, {
    x <- planilha_importacao()
    req(!is.null(x), input$xlsx_col_data, input$xlsx_col_descricao, input$xlsx_col_valor)
    if (input$xlsx_col_data == input$xlsx_col_valor || input$xlsx_col_descricao == input$xlsx_col_valor) {
      showNotification("Escolha colunas diferentes para data, descrição e valor.", type="error"); return()
    }
    descricao <- as.character(x[[input$xlsx_col_descricao]])
    if (!is.null(input$xlsx_col_detalhe) && input$xlsx_col_detalhe != "__none__") {
      detalhe <- as.character(x[[input$xlsx_col_detalhe]])
      descricao <- ifelse(!is.na(detalhe) & nzchar(trimws(detalhe)), paste(descricao, detalhe, sep=" — "), descricao)
    }
    filtro <- filtrar_linhas_extrato(descricao)
    linhas_ignoradas_importacao(filtro$ignoradas)
    tipo <- if (!is.null(input$xlsx_col_tipo) && input$xlsx_col_tipo != "__none__") as.character(x[[input$xlsx_col_tipo]]) else NULL
    previa_importacao(preparar_previa_importacao(x[[input$xlsx_col_data]][filtro$manter], descricao[filtro$manter],
                                                  x[[input$xlsx_col_valor]][filtro$manter],
                                                  if (is.null(tipo)) NULL else tipo[filtro$manter], fonte="importado_xlsx"))
  })

  output$preview_extrato <- renderDT({
    x <- previa_importacao()
    if (is.null(x) || !nrow(x)) return(datatable(data.frame(Aviso="Selecione um OFX ou gere a prévia do XLSX."), rownames=FALSE, options=list(dom="t")))
    exibicao <- data.frame(
      Data=ifelse(is.na(x$data), "", format(x$data, "%d/%m/%Y")),
      Descrição=x$descricao,
      Tipo=x$tipo,
      Categoria=x$categoria,
      Subcategoria=x$subcategoria,
      `Valor (R$)`=vapply(x$valor, fmt_brl, character(1)),
      `% Dela`=ifelse(x$divisao > 0, paste0(x$divisao, "%"), "-"),
      Status=x$status,
      check.names=FALSE, stringsAsFactors=FALSE
    )
    datatable(exibicao, rownames=FALSE, selection=list(mode="multiple"),
              options=list(pageLength=10, scrollX=TRUE,
                           language=list(search="Buscar:", searchPlaceholder="Descrição ou status", paginate=list(previous="Ant", `next`="Próximo"))))
  })

  observeEvent(input$aplicar_classificacao_importacao, {
    x <- previa_importacao()
    sel <- input$preview_extrato_rows_selected
    if (is.null(x) || !length(sel)) {
      showNotification("Selecione uma ou mais linhas da prévia.", type="warning"); return()
    }
    despesas <- sel[x$tipo[sel] %in% c("Debito", "Credito")]
    if (!length(despesas)) {
      showNotification("A seleção não contém despesas para classificar.", type="warning"); return()
    }
    x$categoria[despesas] <- input$import_categoria
    x$subcategoria[despesas] <- input$import_subcategoria
    x$tipo[despesas] <- input$import_tipo_despesa
    x$divisao[despesas] <- if (isTRUE(input$import_dividir)) input$import_divisao_pct else 0
    previa_importacao(x)
  })

  observeEvent(input$confirmar_importacao, {
    x <- previa_importacao()
    if (is.null(x) || !nrow(x)) {
      showNotification("Não há prévia para importar.", type="warning"); return()
    }
    manter <- x$valido & (!x$duplicado | isTRUE(input$importar_duplicados))
    novos <- x[manter, , drop=FALSE]
    if (!nrow(novos)) {
      showNotification("Nenhum lançamento válido e novo para importar. Confira os possíveis duplicados.", type="warning"); return()
    }
    id_inicial <- if (nrow(rv$df) == 0) 1L else max(rv$df$id, na.rm=TRUE) + 1L
    novos$id <- seq(id_inicial, length.out=nrow(novos))
    novos <- novos[, c("id", "data", "descricao", "categoria", "subcategoria", "tipo", "cartao", "vencimento", "valor", "origem", "divisao"), drop=FALSE]
    rv$df <- bind_rows(rv$df, novos)
    salvar_dados(rv$df)
    showNotification(paste(nrow(novos), "lançamentos importados."), type="message")
    previa_importacao(NULL)
  })

  output$status_importacao <- renderUI({
    x <- previa_importacao()
    if (is.null(x) || !nrow(x)) {
      if (linhas_ignoradas_importacao() < 1L) return(NULL)
      return(div(class="text-muted", paste(linhas_ignoradas_importacao(), "linha(s) de saldo ou BB Rende Fácil ignorada(s).")))
    }
    div(class="text-muted",
        paste0(sum(x$valido), " linha(s) reconhecida(s); ", sum(x$duplicado),
               " possível(is) duplicata(s); ", sum(!x$valido), " linha(s) precisam de revisão; ",
               linhas_ignoradas_importacao(), " linha(s) de saldo ou BB Rende Fácil ignorada(s)."))
  })

  # Subcategoria lancamento normal
  output$subcategoria_ui <- renderUI({
    req(input$categoria)
    choices <- if (input$categoria == "Básicos") SUBCATEGORIAS[1:4] else SUBCATEGORIAS[-c(1:4)]
    selectInput("subcategoria", "Subcategoria", choices=choices)
  })
  
  # Subcategoria fixo
  output$fixo_subcategoria_ui <- renderUI({
    req(input$fixo_categoria)
    choices <- if (input$fixo_categoria == "Básicos") SUBCATEGORIAS[1:4] else SUBCATEGORIAS[-c(1:4)]
    selectInput("fixo_subcategoria", "Subcategoria", choices=choices)
  })
  
  # Gera os lancamentos fixos (se ainda nao existirem) para um dado mes
  gerar_fixos_do_mes <- function(mes_ano) {
    if (nrow(rv$fixos) == 0) return(invisible())
    
    fixos_validos <- rv$fixos %>%
      filter(floor_date(ate_mes, "month") >= mes_ano,
             floor_date(mes_inicio, "month") <= mes_ano)
    
    if (nrow(fixos_validos) == 0) return(invisible())
    
    ja_gerados <- rv$df %>%
      filter(origem == "fixo",
             floor_date(vencimento, "month") == mes_ano) %>%
      pull(descricao)
    
    novos <- fixos_validos %>%
      filter(!descricao %in% ja_gerados) %>%
      mutate(
        id           = seq(max(c(rv$df$id, 0L)) + 1L, length.out=n()),
        data         = as.Date(mes_ano) + (as.integer(dia) - 1L),
        vencimento   = as.Date(mes_ano) + (as.integer(dia) - 1L),
        cartao       = "-",
        origem       = "fixo"
      ) %>%
      select(id, data, descricao, categoria, subcategoria,
             tipo, cartao, vencimento, valor, origem, divisao)
    
    if (nrow(novos) == 0) return(invisible())
    
    rv$df <- bind_rows(rv$df, novos)
    salvar_dados(rv$df)
    showNotification(
      paste0(nrow(novos), " lancamento(s) fixo(s) gerado(s) para ", format(mes_ano, "%m/%Y")),
      type="message", duration=4
    )
  }
  
  # Gerar fixos ao mudar o mes (Relatorio)
  observeEvent(input$filtro_mes, {
    mes_ano <- as.Date(paste0("01/", input$filtro_mes), format="%d/%m/%Y")
    gerar_fixos_do_mes(mes_ano)
  })
  
  # Gerar fixos ao mudar o mes (Contas divididas), garante que fixos
  # divididos ja estejam presentes mesmo sem passar pelo Relatorio
  observeEvent(input$credito_venc, {
    req(input$credito_venc != "Todos os meses")
    mes_ano <- as.Date(paste0("01/", input$credito_venc), format="%d/%m/%Y")
    gerar_fixos_do_mes(mes_ano)
  })
  
  # Adicionar lancamento manual
  observeEvent(input$adicionar, {
    req(input$descricao, input$valor)
    if (is.na(input$valor) || input$valor <= 0) {
      showNotification("Informe um valor maior que zero.", type="warning"); return()
    }

    n_parcelas <- if (input$tipo == "Credito" && !is.null(input$parcelas)) {
      max(1L, as.integer(input$parcelas))
    } else {
      1L
    }

    id_inicial <- if (nrow(rv$df)==0) 1L else max(rv$df$id)+1L

    # Divide o valor total pelas parcelas, ajustando centavos na ultima
    # parcela para que a soma bata exatamente com o valor informado.
    valores_parcela <- if (n_parcelas > 1) {
      base <- round(input$valor / n_parcelas, 2)
      valores <- rep(base, n_parcelas)
      valores[n_parcelas] <- round(input$valor - base * (n_parcelas - 1), 2)
      valores
    } else {
      input$valor
    }

    novo <- tibble(
      id           = seq(id_inicial, length.out = n_parcelas),
      data         = as.Date(input$data),
      descricao    = if (n_parcelas > 1) {
        paste0(trimws(input$descricao), " (", seq_len(n_parcelas), "/", n_parcelas, ")")
      } else {
        trimws(input$descricao)
      },
      categoria    = if (input$tipo %in% receitas) "-" else input$categoria,
      subcategoria = if (input$tipo %in% receitas) "Receita" else input$subcategoria,
      tipo         = input$tipo,
      cartao       = if (input$tipo=="Credito") input$cartao else "-",
      vencimento   = if (input$tipo=="Credito") {
        as.Date(input$vencimento) %m+% months(0:(n_parcelas-1))
      } else {
        as.Date(input$data)
      },
      valor        = as.numeric(valores_parcela),
      origem       = "manual",
      divisao      = if (input$tipo %in% c("Debito","Credito") && isTRUE(input$dividir)) input$divisao_pct else 0
    )
    rv$df <- bind_rows(rv$df, novo)
    salvar_dados(rv$df)
    msg <- if (n_parcelas > 1) {
      paste0("'", trimws(input$descricao), "' adicionado em ", n_parcelas,
             "x de ", fmt_brl(valores_parcela[1]), "!")
    } else {
      paste0("'", trimws(input$descricao), "' adicionado!")
    }
    showNotification(msg, type="message", duration=3)
    updateTextInput(session, "descricao", value="")
    updateNumericInput(session, "valor", value=NA)
    updateNumericInput(session, "parcelas", value=1)
    updateDateInput(session, "data", value=Sys.Date())
  })
  
  # Adicionar fixo
  observeEvent(input$adicionar_fixo, {
    req(input$fixo_descricao, input$fixo_valor, input$fixo_dia, input$fixo_ate)
    if (is.na(input$fixo_valor) || input$fixo_valor <= 0) {
      showNotification("Informe um valor maior que zero.", type="warning"); return()
    }
    novo_fixo <- tibble(
      id           = if (nrow(rv$fixos)==0) 1L else max(rv$fixos$id)+1L,
      descricao    = trimws(input$fixo_descricao),
      categoria    = if (input$fixo_tipo %in% receitas) "-" else input$fixo_categoria,
      subcategoria = if (input$fixo_tipo %in% receitas) "Receita" else
        if (is.null(input$fixo_subcategoria)) "Outros" else input$fixo_subcategoria,
      tipo         = input$fixo_tipo,
      cartao       = "-",
      dia          = as.integer(input$fixo_dia),
      mes_inicio   = as.Date(floor_date(Sys.Date(), "month")),
      ate_mes      = as.Date(floor_date(input$fixo_ate, "month")),
      valor        = as.numeric(input$fixo_valor),
      divisao      = if (input$fixo_tipo == "Debito" && isTRUE(input$fixo_dividir)) input$fixo_divisao_pct else 0
    )
    rv$fixos <- bind_rows(rv$fixos, novo_fixo)
    salvar_fixos(rv$fixos)
    showNotification(paste0("'", novo_fixo$descricao, "' salvo como fixo!"),
                     type="message", duration=3)
    updateTextInput(session, "fixo_descricao", value="")
    updateNumericInput(session, "fixo_valor", value=NA)
  })
  
  # Excluir fixo
  observeEvent(input$excluir_fixo, {
    sel <- input$tabela_fixos_rows_selected
    if (is.null(sel) || length(sel)==0) {
      showNotification("Selecione uma linha para excluir.", type="warning"); return()
    }
    ids_excluir <- rv$fixos %>% slice(sel) %>% pull(id)
    rv$fixos <- filter(rv$fixos, !id %in% ids_excluir)
    salvar_fixos(rv$fixos)
    showNotification("Fixo excluido.", type="message")
  })

  # Editar fixo: abre modal preenchido com os dados da linha selecionada
  observeEvent(input$editar_fixo, {
    sel <- input$tabela_fixos_rows_selected
    if (is.null(sel) || length(sel)==0) {
      showNotification("Selecione uma linha para editar.", type="warning"); return()
    }
    linha <- rv$fixos %>% slice(sel)
    editando_fixo_id(linha$id)

    showModal(modalDialog(
      title = "Editar lancamento fixo",
      textInput("edit_fixo_descricao", "Descricao", value = linha$descricao),
      selectInput("edit_fixo_tipo", "Tipo",
                  choices = c("Debito","Receita Fixa","Receita Eventual"),
                  selected = linha$tipo),
      conditionalPanel("input.edit_fixo_tipo == 'Debito'",
        selectInput("edit_fixo_categoria", "Categoria", choices=CATEGORIAS,
                    selected = if (linha$categoria %in% CATEGORIAS) linha$categoria else CATEGORIAS[1]),
        uiOutput("edit_fixo_subcategoria_ui")),
      conditionalPanel("input.edit_fixo_tipo == 'Debito'",
        checkboxInput("edit_fixo_dividir", "Dividir com Sara?", value = linha$divisao > 0),
        conditionalPanel("input.edit_fixo_dividir == true",
          sliderInput("edit_fixo_divisao_pct", "% que ela paga", min=5, max=100, step=5,
                      value = if (linha$divisao > 0) linha$divisao else 50, post="%"))),
      numericInput("edit_fixo_dia", "Dia do mes que cai", value = linha$dia, min=1, max=28, step=1),
      dateInput("edit_fixo_ate", "Repetir ate o mes de", value = linha$ate_mes,
                format="mm/yyyy", language="pt-BR"),
      numericInput("edit_fixo_valor", "Valor (R$)", value = linha$valor, min=0.01, step=0.01),
      div(class="alert alert-warning p-2 mt-2", style="font-size:.85rem;",
          "Isso altera a regra do fixo dai pra frente. Lancamentos ja gerados em meses anteriores nao mudam."),
      footer = tagList(
        modalButton("Cancelar"),
        actionButton("salvar_edicao_fixo", "Salvar", class="btn-primary")
      )
    ))
  })

  output$edit_fixo_subcategoria_ui <- renderUI({
    req(input$edit_fixo_categoria)
    choices <- if (input$edit_fixo_categoria == "Básicos") SUBCATEGORIAS[1:4] else SUBCATEGORIAS[-c(1:4)]
    sel <- isolate({
      linha <- rv$fixos %>% filter(id == editando_fixo_id())
      if (nrow(linha) > 0 && linha$subcategoria[1] %in% choices) linha$subcategoria[1] else choices[1]
    })
    selectInput("edit_fixo_subcategoria", "Subcategoria", choices=choices, selected=sel)
  })

  observeEvent(input$salvar_edicao_fixo, {
    req(editando_fixo_id())
    id_alvo <- editando_fixo_id()
    if (is.na(input$edit_fixo_valor) || input$edit_fixo_valor <= 0) {
      showNotification("Informe um valor maior que zero.", type="warning"); return()
    }
    rv$fixos <- rv$fixos %>%
      mutate(
        descricao = if_else(id == id_alvo, trimws(input$edit_fixo_descricao), descricao),
        categoria = if_else(id == id_alvo,
                             if (input$edit_fixo_tipo %in% receitas) "-" else input$edit_fixo_categoria,
                             categoria),
        subcategoria = if_else(id == id_alvo,
                                if (input$edit_fixo_tipo %in% receitas) "Receita" else
                                  if (is.null(input$edit_fixo_subcategoria)) "Outros" else input$edit_fixo_subcategoria,
                                subcategoria),
        tipo = if_else(id == id_alvo, input$edit_fixo_tipo, tipo),
        dia = if_else(id == id_alvo, as.integer(input$edit_fixo_dia), dia),
        ate_mes = if_else(id == id_alvo, as.Date(floor_date(input$edit_fixo_ate, "month")), ate_mes),
        valor = if_else(id == id_alvo, as.numeric(input$edit_fixo_valor), valor),
        divisao = if_else(id == id_alvo,
                           if (input$edit_fixo_tipo == "Debito" && isTRUE(input$edit_fixo_dividir)) input$edit_fixo_divisao_pct else 0,
                           divisao)
      )
    salvar_fixos(rv$fixos)
    removeModal()
    showNotification("Fixo atualizado!", type="message")
  })
  
  # Excluir lancamento
  observeEvent(input$limpar_sel, {
    sel <- input$tabela_recente_rows_selected
    if (is.null(sel) || length(sel)==0) {
      showNotification("Selecione uma linha para excluir.", type="warning"); return()
    }
    ids_excluir <- rv$df %>% arrange(desc(data), desc(id)) %>% slice(sel) %>% pull(id)
    rv$df <- filter(rv$df, !id %in% ids_excluir)
    salvar_dados(rv$df)
    showNotification("Lancamento excluido.", type="message")
  })

  # Editar lancamento: abre modal preenchido com os dados da linha selecionada
  observeEvent(input$editar_sel, {
    sel <- input$tabela_recente_rows_selected
    if (is.null(sel) || length(sel)==0) {
      showNotification("Selecione uma linha para editar.", type="warning"); return()
    }
    linha <- rv$df %>% arrange(desc(data), desc(id)) %>% slice(sel)
    editando_id(linha$id)

    showModal(modalDialog(
      title = "Editar lancamento",
      dateInput("edit_data", "Data", value = linha$data, format="dd/mm/yyyy", language="pt-BR"),
      textInput("edit_descricao", "Descricao", value = linha$descricao),
      selectInput("edit_tipo", "Tipo",
                  choices = c("Debito","Credito","Receita Fixa","Receita Eventual"),
                  selected = linha$tipo),
      conditionalPanel("input.edit_tipo == 'Debito' || input.edit_tipo == 'Credito'",
        selectInput("edit_categoria", "Categoria", choices=CATEGORIAS,
                    selected = if (linha$categoria %in% CATEGORIAS) linha$categoria else CATEGORIAS[1]),
        uiOutput("edit_subcategoria_ui")),
      conditionalPanel("input.edit_tipo == 'Credito'",
        selectInput("edit_cartao", "Tipo de Credito", choices=c("Cartao","Outros"),
                    selected = if (linha$cartao %in% c("Cartao","Outros")) linha$cartao else "Cartao"),
        dateInput("edit_vencimento", "Vencimento da fatura", value = linha$vencimento,
                  format="dd/mm/yyyy", language="pt-BR")),
      conditionalPanel("input.edit_tipo == 'Debito' || input.edit_tipo == 'Credito'",
        checkboxInput("edit_dividir", "Dividir com Sara?", value = linha$divisao > 0),
        conditionalPanel("input.edit_dividir == true",
          sliderInput("edit_divisao_pct", "% que ela paga", min=5, max=100, step=5,
                      value = if (linha$divisao > 0) linha$divisao else 50, post="%"))),
      numericInput("edit_valor", "Valor (R$)", value = linha$valor, min=0.01, step=0.01),
      footer = tagList(
        modalButton("Cancelar"),
        actionButton("salvar_edicao", "Salvar", class="btn-primary")
      )
    ))
  })

  output$edit_subcategoria_ui <- renderUI({
    req(input$edit_categoria)
    choices <- if (input$edit_categoria == "Básicos") SUBCATEGORIAS[1:4] else SUBCATEGORIAS[-c(1:4)]
    sel <- isolate({
      linha <- rv$df %>% filter(id == editando_id())
      if (nrow(linha) > 0 && linha$subcategoria[1] %in% choices) linha$subcategoria[1] else choices[1]
    })
    selectInput("edit_subcategoria", "Subcategoria", choices=choices, selected=sel)
  })

  observeEvent(input$salvar_edicao, {
    req(editando_id())
    id_alvo <- editando_id()
    if (is.na(input$edit_valor) || input$edit_valor <= 0) {
      showNotification("Informe um valor maior que zero.", type="warning"); return()
    }
    rv$df <- rv$df %>%
      mutate(
        data = if_else(id == id_alvo, as.Date(input$edit_data), data),
        descricao = if_else(id == id_alvo, trimws(input$edit_descricao), descricao),
        categoria = if_else(id == id_alvo,
                             if (input$edit_tipo %in% receitas) "-" else input$edit_categoria,
                             categoria),
        subcategoria = if_else(id == id_alvo,
                                if (input$edit_tipo %in% receitas) "Receita" else input$edit_subcategoria,
                                subcategoria),
        tipo = if_else(id == id_alvo, input$edit_tipo, tipo),
        cartao = if_else(id == id_alvo,
                          if (input$edit_tipo == "Credito") input$edit_cartao else "-",
                          cartao),
        vencimento = if_else(id == id_alvo,
                              if (input$edit_tipo == "Credito") as.Date(input$edit_vencimento) else as.Date(input$edit_data),
                              vencimento),
        valor = if_else(id == id_alvo, as.numeric(input$edit_valor), valor),
        divisao = if_else(id == id_alvo,
                           if (input$edit_tipo %in% c("Debito","Credito") && isTRUE(input$edit_dividir)) input$edit_divisao_pct else 0,
                           divisao)
      )
    salvar_dados(rv$df)
    removeModal()
    showNotification("Lancamento atualizado!", type="message")
  })
  
  # Tabela recente
  output$tabela_recente <- renderDT({
    rv$df %>%
      arrange(desc(data), desc(id)) %>%
      mutate(
        DataOrd   = as.numeric(data),
        Data      = format(data, "%d/%m/%Y"),
        Vencimento = if_else(tipo=="Credito", format(vencimento,"%d/%m/%Y"), "-"),
        Origem    = if_else(origem=="fixo", "Auto", if_else(grepl("^(OFXID:|importado_)", origem), "Importado", "Manual")),
        Divisao   = if_else(divisao > 0, paste0(divisao, "%"), "-"),
        Valor     = fmt_brl(valor)
      ) %>%
      select(Data, Descricao=descricao, Subcategoria=subcategoria,
             Tipo=tipo, Origem, `Valor (R$)`=Valor, Vencimento, `% Dela`=Divisao, DataOrd) %>%
      datatable(selection="single", rownames=FALSE,
                options=list(dom="ftp", pageLength=10,
                             columnDefs=list(
                               list(visible=FALSE, targets=8),
                               list(orderData=8, targets=0)
                             ),
                             language=list(
                               search="Buscar:",
                               searchPlaceholder="Descricao, categoria, etc.",
                               paginate=list(previous="Ant", `next`="Pro"),
                               info="Mostrando _START_ a _END_ de _TOTAL_")))
  })
  
  # Tabela fixos
  output$tabela_fixos <- renderDT({
    rv$fixos %>%
      mutate(`Dia do mes`=dia, `Desde`=format(mes_inicio,"%m/%Y"),
             `Ate`=format(ate_mes,"%m/%Y"), Valor=fmt_brl(valor),
             `% Dela`=if_else(divisao > 0, paste0(divisao, "%"), "-")) %>%
      select(Descricao=descricao, Subcategoria=subcategoria,
             Tipo=tipo, `Dia do mes`, `Desde`, `Ate`, Valor, `% Dela`) %>%
      datatable(selection="single", rownames=FALSE,
                options=list(dom="t", pageLength=20))
  })
  
  # Dados do mes
  dados_mes <- reactive({
    req(input$filtro_mes)
    mes_ano <- as.Date(paste0("01/", input$filtro_mes), format="%d/%m/%Y")
    rv$df %>%
      filter(floor_date(vencimento,"month") == mes_ano) %>%
      mutate(
        # parte que voce efetivamente paga (desconta o que e dividido/reembolsado)
        valor_pessoal = if_else(tipo %in% c("Debito","Credito"),
                                valor * (1 - divisao/100),
                                valor)
      )
  })
  
  # Resumo lateral
  output$resumo_lateral <- renderUI({
    df  <- dados_mes()
    rec <- sum(df$valor[df$tipo %in% receitas], na.rm=TRUE)
    des <- sum(df$valor_pessoal[df$tipo %in% c("Debito","Credito")], na.rm=TRUE)
    sal_mes <- rec - des

    # Saldo acumulado: soma receitas - despesas de todos os meses ate o mes selecionado (inclusive)
    mes_ano <- as.Date(paste0("01/", input$filtro_mes), format="%d/%m/%Y")
    historico <- rv$df %>%
      filter(floor_date(vencimento, "month") <= mes_ano) %>%
      mutate(
        valor_pessoal = if_else(tipo %in% c("Debito","Credito"),
                                 valor * (1 - divisao/100),
                                 valor)
      )
    rec_acum <- sum(historico$valor[historico$tipo %in% receitas], na.rm=TRUE)
    des_acum <- sum(historico$valor_pessoal[historico$tipo %in% c("Debito","Credito")], na.rm=TRUE)
    sal_acum <- rec_acum - des_acum

    kpi <- function(label, val, cor, subtexto=NULL) {
      div(class="mb-3",
          tags$small(class="text-muted", label),
          tags$h5(class=paste("fw-bold", cor), fmt_brl(val)),
          if (!is.null(subtexto)) tags$small(class="text-muted", subtexto))
    }
    tagList(
      kpi("Receitas do mes", rec, "text-success"),
      kpi("Despesas do mes", des, "text-danger"),
      kpi("Saldo do mes", sal_mes, if(sal_mes>=0) "text-success" else "text-danger"),
      hr(),
      kpi("Saldo acumulado", sal_acum, if(sal_acum>=0) "text-success" else "text-danger",
          paste0("Somando todos os meses ate ", input$filtro_mes)),
      hr(),
      tags$small(class="text-muted", paste0(nrow(df)," lancamentos no mes"))
    )
  })
  
  # Grafico fluxo
  output$graf_fluxo <- renderPlot({
    df <- dados_mes()
    if (nrow(df)==0) return(NULL)
    tibble(
      Tipo  = c("Receita","Despesa"),
      Total = c(
        sum(df$valor[df$tipo %in% receitas], na.rm=TRUE),
        sum(df$valor_pessoal[df$tipo %in% c("Debito","Credito")], na.rm=TRUE)
      )
    ) %>%
      ggplot(aes(x=Tipo, y=Total, fill=Tipo)) +
      geom_col(width=0.5, show.legend=FALSE) +
      geom_text(aes(label=fmt_brl(Total)), vjust=-0.4,
                fontface="bold", size=3.8, color="#333") +
      scale_fill_manual(values=c(Receita=COR_RECEITA, Despesa=COR_DESPESA)) +
      scale_y_continuous(expand=expansion(mult=c(0,.18)),
                         labels=label_number(big.mark=".", decimal.mark=",")) +
      labs(x=NULL, y="R$", title=paste("Fluxo -", input$filtro_mes)) +
      tema_app
  })
  
  # Grafico categorias
  output$graf_cat <- renderPlot({
    df <- dados_mes() %>% filter(tipo %in% c("Debito","Credito"))
    if (nrow(df)==0) return(NULL)
    df %>%
      group_by(subcategoria) %>%
      summarise(total=sum(valor_pessoal), .groups="drop") %>%
      arrange(total) %>%
      mutate(subcategoria=factor(subcategoria, levels=subcategoria),
             pct=total/sum(total)) %>%
      ggplot(aes(x=subcategoria, y=total, fill=subcategoria)) +
      geom_col(width=0.65, show.legend=FALSE) +
      geom_text(aes(label=paste0(fmt_brl(total),"\n(",
                                 scales::percent(pct,accuracy=1),")")),
                hjust=-0.05, size=2.9, color="#333", lineheight=1.1) +
      scale_fill_manual(values=CORES_SUBCAT) +
      scale_y_continuous(expand=expansion(mult=c(0,.35))) +
      coord_flip() +
      labs(x=NULL, y="R$", title="Despesas por Categoria") +
      tema_app
  })
  
  # Grafico historico
  output$graf_historico <- renderPlot({
    df <- rv$df
    if (nrow(df)==0) return(NULL)
    df %>%
      mutate(
        mes = floor_date(vencimento,"month"),
        valor_pessoal = if_else(tipo %in% c("Debito","Credito"),
                                valor * (1 - divisao/100),
                                valor)
      ) %>%
      group_by(mes, tipo_grupo=if_else(tipo %in% receitas,"Receita","Despesa")) %>%
      summarise(total=sum(valor_pessoal), .groups="drop") %>%
      ggplot(aes(x=mes, y=total, color=tipo_grupo, group=tipo_grupo)) +
      geom_line(linewidth=1.2) +
      geom_point(size=3) +
      scale_color_manual(values=c(Receita=COR_RECEITA, Despesa=COR_DESPESA), name=NULL) +
      scale_x_date(date_breaks="1 month", date_labels="%b/%y") +
      scale_y_continuous(labels=label_number(big.mark=".", decimal.mark=",")) +
      labs(x=NULL, y="R$", title="Historico Mensal - Receitas vs Despesas") +
      tema_app + theme(legend.position="top")
  })
  
  # ── Dados do mes selecionado: todas as contas divididas (Debito e Credito) ──
  # Debito filtra pela data da compra; Credito filtra pelo vencimento da fatura
  # (mesmo criterio usado nos relatorios/graficos)
  dados_fatura <- reactive({
    req(input$credito_venc)
    
    base <- rv$df %>%
      filter(tipo %in% c("Debito","Credito"), divisao > 0) %>%
      mutate(mes_ref = if_else(tipo == "Debito",
                               floor_date(data, "month"),
                               floor_date(vencimento, "month")))
    
    if (input$credito_venc == "Todos os meses") {
      base
    } else {
      mes_ano <- as.Date(paste0("01/", input$credito_venc), format="%d/%m/%Y")
      base %>% filter(mes_ref == mes_ano)
    }
  })
  
  # ── Resumo das contas divididas ───────────────────────────
  output$resumo_fatura <- renderUI({
    df <- dados_fatura()
    
    total_dividido <- sum(df$valor, na.rm=TRUE)
    total_ela       <- sum(df$valor * df$divisao / 100, na.rm=TRUE)
    total_seu        <- total_dividido - total_ela
    n_divididas      <- nrow(df)
    
    kpi <- function(label, val, cor, subtexto=NULL) {
      div(class="mb-3",
          tags$small(class="text-muted", label),
          tags$h5(class=paste("fw-bold", cor), fmt_brl(val)),
          if (!is.null(subtexto))
            tags$small(class="text-muted", subtexto)
      )
    }
    
    tagList(
      kpi("Total dividido",   total_dividido, "text-dark"),
      kpi("Sua parte",        total_seu,      "text-primary"),
      hr(),
      div(class="card border-warning mb-2",
          div(class="card-body p-3",
              tags$p(class="text-muted small mb-1", "Parte da Sara"),
              tags$h4(class="fw-bold text-warning mb-0", fmt_brl(total_ela)),
              tags$small(class="text-muted",
                         paste0(n_divididas, " conta(s) dividida(s)"))
          )
      ),
      hr(),
      tags$small(class="text-muted",
                 paste0(nrow(df), " lancamento(s) dividido(s) no mes"))
    )
  })
  
  # ── Tabela de contas divididas ─────────────────────────────
  output$tabela_credito <- renderDT({
    df <- dados_fatura()
    if (nrow(df) == 0) {
      return(datatable(data.frame(Mensagem="Nenhuma conta dividida neste mes."),
                       rownames=FALSE, options=list(dom="t")))
    }
    
    df %>%
      arrange(data) %>%
      mutate(
        Data        = format(data, "%d/%m/%Y"),
        Vencimento  = if_else(tipo=="Credito", format(vencimento,"%d/%m/%Y"), "-"),
        `Valor (R$)`= fmt_brl(valor),
        `% Dela`    = paste0(divisao, "%"),
        `Ela paga`  = fmt_brl(valor * divisao / 100),
        `Voce paga` = fmt_brl(valor * (1 - divisao/100))
      ) %>%
      select(Data, Descricao=descricao, Tipo=tipo, Subcategoria=subcategoria,
             `Valor (R$)`, `% Dela`, `Ela paga`, `Voce paga`, Vencimento) %>%
      datatable(
        rownames = FALSE,
        options  = list(dom="tp", pageLength=20,
                        language=list(
                          paginate=list(previous="Ant", `next`="Pro"),
                          info="Mostrando _START_ a _END_ de _TOTAL_")),
        class = "stripe hover"
      )
  }, server = FALSE)  # server = FALSE: todas as linhas ficam no navegador (necessario p/ copiar na ordem da tela)

  # Retorno do botao "Copiar" (JS em ui.R) da aba Divisao de bens
  observeEvent(input$copia_resultado, {
    r <- input$copia_resultado
    if (isTRUE(r$ok)) {
      showNotification(
        paste0(r$linhas, " linha(s) e ", r$colunas, " coluna(s) copiadas."),
        type = "message", duration = 3
      )
    } else {
      msg <- switch(
        r$motivo,
        sem_colunas = "Selecione ao menos uma coluna para copiar.",
        sem_dados   = "Nao ha linhas na tabela para copiar.",
        sem_tabela  = "A tabela ainda nao carregou.",
        "Nao foi possivel copiar. Verifique a permissao de area de transferencia do navegador."
      )
      showNotification(msg, type = "warning")
    }
  })

  # ── Investimentos ──────────────────────────────────────────

  observeEvent(input$adicionar_investimento, {
    req(input$invest_descricao, input$invest_aportado)
    if (is.na(input$invest_aportado) || input$invest_aportado <= 0) {
      showNotification("Informe um valor aportado maior que zero.", type="warning"); return()
    }
    valor_atual_manual <- if (is.na(input$invest_atual) || input$invest_atual <= 0) {
      NA_real_
    } else {
      as.numeric(input$invest_atual)
    }
    rentab <- if (is.na(input$invest_rentabilidade)) 0 else as.numeric(input$invest_rentabilidade)

    novo_invest <- tibble(
      id = if (nrow(rv$investimentos)==0) 1L else max(rv$investimentos$id)+1L,
      data = as.Date(input$invest_data),
      descricao = trimws(input$invest_descricao),
      tipo = input$invest_tipo,
      valor_aportado = as.numeric(input$invest_aportado),
      rentabilidade_aa = rentab,
      valor_atual = valor_atual_manual
    )
    rv$investimentos <- bind_rows(rv$investimentos, novo_invest)
    salvar_investimentos(rv$investimentos)
    showNotification(paste0("'", novo_invest$descricao, "' adicionado aos investimentos!"),
                      type="message", duration=3)
    updateTextInput(session, "invest_descricao", value="")
    updateNumericInput(session, "invest_aportado", value=NA)
    updateNumericInput(session, "invest_rentabilidade", value=NA)
    updateNumericInput(session, "invest_atual", value=NA)
  })

  observeEvent(input$excluir_investimento, {
    sel <- input$tabela_investimentos_rows_selected
    if (is.null(sel) || length(sel)==0) {
      showNotification("Selecione uma linha para excluir.", type="warning"); return()
    }
    ids_excluir <- rv$investimentos %>% arrange(desc(data)) %>% slice(sel) %>% pull(id)
    rv$investimentos <- filter(rv$investimentos, !id %in% ids_excluir)
    salvar_investimentos(rv$investimentos)
    showNotification("Investimento excluido.", type="message")
  })

  observeEvent(input$editar_investimento, {
    sel <- input$tabela_investimentos_rows_selected
    if (is.null(sel) || length(sel)==0) {
      showNotification("Selecione uma linha para editar.", type="warning"); return()
    }
    linha <- rv$investimentos %>% arrange(desc(data)) %>% slice(sel)
    editando_invest_id(linha$id)

    showModal(modalDialog(
      title = "Editar investimento",
      dateInput("edit_invest_data", "Data do aporte", value = linha$data,
                format="dd/mm/yyyy", language="pt-BR"),
      textInput("edit_invest_descricao", "Descricao", value = linha$descricao),
      selectInput("edit_invest_tipo", "Tipo",
                  choices = c("Renda Fixa","Fundos","Acoes","Cripto","Outros"),
                  selected = linha$tipo),
      numericInput("edit_invest_aportado", "Valor aportado (R$)",
                   value = linha$valor_aportado, min=0.01, step=0.01),
      numericInput("edit_invest_rentabilidade", "Rentabilidade (% ao ano)",
                   value = if (is.na(linha$rentabilidade_aa)) NA else linha$rentabilidade_aa,
                   min=-100, max=1000, step=0.1),
      numericInput("edit_invest_atual", "Valor atual - manual (R$, opcional)",
                   value = if (is.na(linha$valor_atual)) NA else linha$valor_atual,
                   min=0.01, step=0.01),
      div(class="alert alert-info p-2", style="font-size:.85rem;",
          "Deixe 'Valor atual' em branco para usar a estimativa pela rentabilidade."),
      footer = tagList(
        modalButton("Cancelar"),
        actionButton("salvar_edicao_investimento", "Salvar", class="btn-primary")
      )
    ))
  })

  observeEvent(input$salvar_edicao_investimento, {
    req(editando_invest_id())
    id_alvo <- editando_invest_id()
    if (is.na(input$edit_invest_aportado) || input$edit_invest_aportado <= 0) {
      showNotification("Informe um valor aportado maior que zero.", type="warning"); return()
    }
    rentab <- if (is.na(input$edit_invest_rentabilidade)) 0 else as.numeric(input$edit_invest_rentabilidade)
    valor_atual_manual <- if (is.na(input$edit_invest_atual) || input$edit_invest_atual <= 0) {
      NA_real_
    } else {
      as.numeric(input$edit_invest_atual)
    }
    rv$investimentos <- rv$investimentos %>%
      mutate(
        data = if_else(id == id_alvo, as.Date(input$edit_invest_data), data),
        descricao = if_else(id == id_alvo, trimws(input$edit_invest_descricao), descricao),
        tipo = if_else(id == id_alvo, input$edit_invest_tipo, tipo),
        valor_aportado = if_else(id == id_alvo, as.numeric(input$edit_invest_aportado), valor_aportado),
        rentabilidade_aa = if_else(id == id_alvo, rentab, rentabilidade_aa),
        valor_atual = if_else(id == id_alvo, valor_atual_manual, valor_atual)
      )
    salvar_investimentos(rv$investimentos)
    removeModal()
    showNotification("Investimento atualizado!", type="message")
  })

  # Resgate: abre modal pra escolher valor e data do resgate
  observeEvent(input$resgatar_investimento, {
    sel <- input$tabela_investimentos_rows_selected
    if (is.null(sel) || length(sel)==0) {
      showNotification("Selecione uma linha para resgatar.", type="warning"); return()
    }
    linha <- rv$investimentos %>% arrange(desc(data)) %>% slice(sel)
    editando_invest_id(linha$id)

    valor_disponivel <- calcular_valor_estimado(linha$valor_aportado, linha$rentabilidade_aa,
                                                 linha$data, linha$valor_atual)

    showModal(modalDialog(
      title = paste0("Resgatar — ", linha$descricao),
      div(class="alert alert-info p-2 mb-2", style="font-size:.85rem;",
          paste0("Valor estimado disponivel hoje: ", fmt_brl(valor_disponivel))),
      dateInput("resgate_data", "Data do resgate", value=Sys.Date(),
                format="dd/mm/yyyy", language="pt-BR"),
      numericInput("resgate_valor", "Valor a resgatar (R$)",
                   value = round(valor_disponivel, 2), min=0.01, step=0.01),
      div(class="alert alert-warning p-2", style="font-size:.85rem;",
          "Isso cria automaticamente um lancamento de Receita Eventual na aba Lancar. Se o valor resgatado cobrir o total disponivel, o investimento e removido da lista; caso contrario, o valor aportado restante e reduzido proporcionalmente."),
      footer = tagList(
        modalButton("Cancelar"),
        actionButton("confirmar_resgate", "Confirmar resgate", class="btn-warning")
      )
    ))
  })

  observeEvent(input$confirmar_resgate, {
    req(editando_invest_id())
    id_alvo <- editando_invest_id()
    linha <- rv$investimentos %>% filter(id == id_alvo)
    if (nrow(linha) == 0) { removeModal(); return() }

    if (is.na(input$resgate_valor) || input$resgate_valor <= 0) {
      showNotification("Informe um valor de resgate maior que zero.", type="warning"); return()
    }

    valor_disponivel <- calcular_valor_estimado(linha$valor_aportado, linha$rentabilidade_aa,
                                                 linha$data, linha$valor_atual)
    valor_resgate <- min(input$resgate_valor, valor_disponivel)

    # Cria o lancamento de Receita Eventual automaticamente
    novo_lanc <- tibble(
      id = if (nrow(rv$df)==0) 1L else max(rv$df$id)+1L,
      data = as.Date(input$resgate_data),
      descricao = paste0("Resgate - ", linha$descricao),
      categoria = "-",
      subcategoria = "Receita",
      tipo = "Receita Eventual",
      cartao = "-",
      vencimento = as.Date(input$resgate_data),
      valor = as.numeric(valor_resgate),
      origem = "manual",
      divisao = 0
    )
    rv$df <- bind_rows(rv$df, novo_lanc)
    salvar_dados(rv$df)

    # Atualiza ou remove o investimento
    if (valor_resgate >= valor_disponivel - 0.005) {
      rv$investimentos <- filter(rv$investimentos, id != id_alvo)
    } else {
      fracao_restante <- 1 - (valor_resgate / valor_disponivel)
      rv$investimentos <- rv$investimentos %>%
        mutate(
          valor_aportado = if_else(id == id_alvo, valor_aportado * fracao_restante, valor_aportado),
          valor_atual = if_else(id == id_alvo & !is.na(valor_atual), valor_atual * fracao_restante, valor_atual)
        )
    }
    salvar_investimentos(rv$investimentos)
    removeModal()
    showNotification(paste0("Resgate de ", fmt_brl(valor_resgate), " lancado em Receita Eventual!"),
                      type="message", duration=5)
  })

  output$tabela_investimentos <- renderDT({
    rv$investimentos %>%
      arrange(desc(data)) %>%
      mutate(
        valor_estimado = calcular_valor_estimado(valor_aportado, rentabilidade_aa, data, valor_atual),
        Data = format(data, "%d/%m/%Y"),
        `Aportado (R$)` = fmt_brl(valor_aportado),
        `Rentab. (% a.a.)` = if_else(is.na(rentabilidade_aa) | rentabilidade_aa == 0, "-",
                                      paste0(rentabilidade_aa, "%")),
        `Estimado hoje (R$)` = fmt_brl(valor_estimado),
        `Rentab. acumulada` = paste0(round((valor_estimado/valor_aportado - 1) * 100, 1), "%")
      ) %>%
      select(Data, Descricao=descricao, Tipo=tipo,
             `Aportado (R$)`, `Rentab. (% a.a.)`, `Estimado hoje (R$)`, `Rentab. acumulada`) %>%
      datatable(selection="single", rownames=FALSE,
                options=list(dom="tp", pageLength=15,
                             language=list(
                               paginate=list(previous="Ant", `next`="Pro"),
                               info="Mostrando _START_ a _END_ de _TOTAL_")))
  })

  output$graf_investimentos <- renderPlot({
    df <- rv$investimentos
    if (nrow(df) == 0) return(NULL)

    df %>%
      group_by(tipo) %>%
      summarise(total = sum(valor_aportado), .groups="drop") %>%
      arrange(total) %>%
      mutate(tipo = factor(tipo, levels=tipo),
             pct = total / sum(total)) %>%
      ggplot(aes(x=tipo, y=total, fill=tipo)) +
      geom_col(width=0.65, show.legend=FALSE) +
      geom_text(aes(label=paste0(fmt_brl(total), " (", scales::percent(pct, accuracy=1), ")")),
                hjust=-0.05, size=3.4, color="#333") +
      scale_fill_manual(values=CORES_INVEST) +
      scale_y_continuous(expand=expansion(mult=c(0,.35))) +
      coord_flip() +
      labs(x=NULL, y="R$",
           title=paste0("Total investido: ", fmt_brl(sum(df$valor_aportado, na.rm=TRUE)))) +
      tema_app
  })
}

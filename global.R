# Configuracao, dados, categorias e paleta do app rev01.
## Baixar e Carregar Pacotes ##
library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)
library(scales)
library(DT)
library(lubridate)
library(DBI)
library(RPostgres)
library(shinymanager)

## ── Login do app ──────────────────────────────────────────────────────
# No Connect Cloud, configure em Settings > Environment Variables:
#   APP_USER     -> nome de usuario para login
#   APP_PASSWORD -> senha para login
# Se essas variaveis nao existirem (ex: rodando localmente com runApp()),
# usa um usuario/senha padrao soh para nao travar o desenvolvimento local.
CREDENCIAIS <- data.frame(
  user     = Sys.getenv("APP_USER", "admin"),
  password = Sys.getenv("APP_PASSWORD", "admin"),
  stringsAsFactors = FALSE
)

DATA_FILE  <- "lancamentos.rds"
FIXOS_FILE <- "fixos.rds"

## ── Persistencia: Supabase/Postgres (producao) ou .rds local (dev) ──────
# No Connect Cloud, configure estas variaveis em Settings > Environment Variables:
#   SUPABASE_HOST, SUPABASE_PORT, SUPABASE_DB, SUPABASE_USER, SUPABASE_PASSWORD
# Se essas variaveis nao existirem (ex: rodando localmente com runApp()),
# o app usa os arquivos .rds locais automaticamente.

USA_SUPABASE <- nzchar(Sys.getenv("SUPABASE_HOST")) && nzchar(Sys.getenv("SUPABASE_PASSWORD"))
SUPABASE_ERROS <- character()

registrar_erro_supabase <- function(tabela, erro) {
  detalhe <- conditionMessage(erro)
  SUPABASE_ERROS <<- c(SUPABASE_ERROS, paste0(tabela, ": ", detalhe))
  warning(paste0("Falha ao consultar a tabela ", tabela, " no Supabase: ", detalhe), call.=FALSE)
  NULL
}

conectar_db <- function() {
  dbConnect(
    RPostgres::Postgres(),
    host     = Sys.getenv("SUPABASE_HOST"),
    port     = as.integer(Sys.getenv("SUPABASE_PORT", "5432")),
    dbname   = Sys.getenv("SUPABASE_DB", "postgres"),
    user     = Sys.getenv("SUPABASE_USER"),
    password = Sys.getenv("SUPABASE_PASSWORD")
  )
}

carregar_dados <- function() {
  if (USA_SUPABASE) {
    df <- tryCatch({
      con <- conectar_db()
      on.exit(dbDisconnect(con))
      dbGetQuery(con, "SELECT * FROM lancamentos ORDER BY id")
    }, error = function(e) registrar_erro_supabase("lancamentos", e))

    if (is.null(df) || nrow(df) == 0) {
      tibble(
        id = integer(), data = as.Date(character()),
        descricao = character(), categoria = character(),
        subcategoria = character(), tipo = character(),
        cartao = character(), vencimento = as.Date(character()),
        valor = numeric(), origem = character(),
        divisao = numeric()
      )
    } else {
      df <- as_tibble(df)
      df$data       <- as.Date(df$data)
      df$vencimento <- as.Date(df$vencimento)
      if (!"origem" %in% names(df)) df$origem <- "manual"
      if (!"divisao" %in% names(df)) df$divisao <- 0
      df
    }
  } else if (file.exists(DATA_FILE)) {
    df <- readRDS(DATA_FILE)
    if (!"origem" %in% names(df)) df$origem <- "manual"
    if (!"divisao" %in% names(df)) df$divisao <- 0
    df
  } else {
    tibble(
      id = integer(), data = as.Date(character()),
      descricao = character(), categoria = character(),
      subcategoria = character(), tipo = character(),
      cartao = character(), vencimento = as.Date(character()),
      valor = numeric(), origem = character(),
      divisao = numeric()
    )
  }
}

carregar_fixos <- function() {
  if (USA_SUPABASE) {
    df <- tryCatch({
      con <- conectar_db()
      on.exit(dbDisconnect(con))
      dbGetQuery(con, "SELECT * FROM fixos ORDER BY id")
    }, error = function(e) registrar_erro_supabase("fixos", e))

    if (is.null(df) || nrow(df) == 0) {
      tibble(
        id = integer(), descricao = character(),
        categoria = character(), subcategoria = character(),
        tipo = character(), cartao = character(),
        dia = integer(), mes_inicio = as.Date(character()),
        ate_mes = as.Date(character()),
        valor = numeric(), divisao = numeric()
      )
    } else {
      df <- as_tibble(df)
      df$ate_mes <- as.Date(df$ate_mes)
      if (!"divisao" %in% names(df)) df$divisao <- 0
      if (!"mes_inicio" %in% names(df)) df$mes_inicio <- as.Date("2000-01-01")
      df$mes_inicio <- as.Date(df$mes_inicio)
      df
    }
  } else if (file.exists(FIXOS_FILE)) {
    df <- readRDS(FIXOS_FILE)
    if (!"divisao" %in% names(df)) df$divisao <- 0
    if (!"mes_inicio" %in% names(df)) df$mes_inicio <- as.Date("2000-01-01")
    df
  } else {
    tibble(
      id = integer(), descricao = character(),
      categoria = character(), subcategoria = character(),
      tipo = character(), cartao = character(),
      dia = integer(), mes_inicio = as.Date(character()),
      ate_mes = as.Date(character()),
      valor = numeric(), divisao = numeric()
    )
  }
}

salvar_dados <- function(df) {
  if (USA_SUPABASE) {
    con <- conectar_db()
    on.exit(dbDisconnect(con))
    dbExecute(con, "DELETE FROM lancamentos")
    if (nrow(df) > 0) dbAppendTable(con, "lancamentos", df)
  } else {
    saveRDS(df, DATA_FILE)
  }
}

salvar_fixos <- function(df) {
  if (USA_SUPABASE) {
    con <- conectar_db()
    on.exit(dbDisconnect(con))
    dbExecute(con, "DELETE FROM fixos")
    if (nrow(df) > 0) dbAppendTable(con, "fixos", df)
  } else {
    saveRDS(df, FIXOS_FILE)
  }
}

## ── Investimentos ────────────────────────────────────────────────────
INVEST_FILE <- "investimentos.rds"

carregar_investimentos <- function() {
  if (USA_SUPABASE) {
    df <- tryCatch({
      con <- conectar_db()
      on.exit(dbDisconnect(con))
      dbGetQuery(con, "SELECT * FROM investimentos ORDER BY id")
    }, error = function(e) registrar_erro_supabase("investimentos", e))

    if (is.null(df) || nrow(df) == 0) {
      tibble(
        id = integer(), data = as.Date(character()),
        descricao = character(), tipo = character(),
        valor_aportado = numeric(), rentabilidade_aa = numeric(),
        valor_atual = numeric()
      )
    } else {
      df <- as_tibble(df)
      df$data <- as.Date(df$data)
      if (!"rentabilidade_aa" %in% names(df)) df$rentabilidade_aa <- 0
      df
    }
  } else if (file.exists(INVEST_FILE)) {
    df <- readRDS(INVEST_FILE)
    if (!"rentabilidade_aa" %in% names(df)) df$rentabilidade_aa <- 0
    df
  } else {
    tibble(
      id = integer(), data = as.Date(character()),
      descricao = character(), tipo = character(),
      valor_aportado = numeric(), rentabilidade_aa = numeric(),
      valor_atual = numeric()
    )
  }
}

salvar_investimentos <- function(df) {
  if (USA_SUPABASE) {
    con <- conectar_db()
    on.exit(dbDisconnect(con))
    dbExecute(con, "DELETE FROM investimentos")
    if (nrow(df) > 0) dbAppendTable(con, "investimentos", df)
  } else {
    saveRDS(df, INVEST_FILE)
  }
}

# Valor estimado na data de referencia (padrao hoje), via juros compostos
# com base na rentabilidade ao ano. Se valor_atual (override manual) estiver
# preenchido, ele prevalece sobre a estimativa.
calcular_valor_estimado <- function(valor_aportado, rentabilidade_aa, data_aporte,
                                     valor_atual = NA_real_, data_ref = Sys.Date()) {
  dplyr::if_else(
    !is.na(valor_atual),
    valor_atual,
    dplyr::if_else(
      is.na(rentabilidade_aa) | rentabilidade_aa == 0,
      valor_aportado,
      valor_aportado * (1 + rentabilidade_aa/100) ^ (as.numeric(data_ref - data_aporte) / 365)
    )
  )
}

CATEGORIAS   <- c("Básicos", "Extras")
SUBCATEGORIAS <- c("Moradia", "Saúde", "Alimentação", "Transporte",
                   "Comprinhas", "Presentes", "Lazer", "Outros")
receitas <- c("Receita Fixa", "Receita Eventual")

# Colunas da tabela da aba "Divisao de bens", na mesma ordem em que aparecem
# (usada no seletor de colunas para copiar; os nomes precisam bater com o
# select() de output$tabela_credito no server.R)
COLUNAS_DIVISAO <- c("Data", "Descricao", "Tipo", "Subcategoria", "Valor (R$)",
                     "% Dela", "Ela paga", "Voce paga", "Vencimento")

## Paleta principal do app (#90d7ff, #c9f9ff, #bfd0e0, #b8b3be): variacoes
## dentro da mesma familia azul / ciano / cinza-azulado / cinza-arroxeado,
## com saturacao/contraste suficiente pra distinguir varias categorias.
CORES_SUBCAT <- c(
  Moradia="#2e86ab", `Alimentação`="#5aa9c4", Transporte="#4fc3d9",
  `Saúde`="#9b8aa3", Presentes="#6b7f99", Lazer="#7eb8d4",
  Comprinhas="#8a9bb0", Outros="#a8a2ad",
  # Cores antigas mantidas para gráficos de lançamentos já registrados.
  Alimentacao="#5aa9c4", Saude="#9b8aa3", Educacao="#6b7f99",
  Assinaturas="#3f5f7a", Investimento="#705f78"
)

# Verde e vermelho do grafico de Receita x Despesa — mantidos como estavam
COR_RECEITA <- "#3fae6a"
COR_DESPESA <- "#d1495b"

# Cores para o grafico de distribuicao de investimentos por tipo
CORES_INVEST <- c(
  "Renda Fixa"="#2e86ab", "Fundos"="#4fc3d9", "Acoes"="#6b7f99",
  "Cripto"="#9b8aa3", "Outros"="#a8a2ad"
)

tema_app <- theme_minimal(base_family = "sans") +
  theme(
    plot.background = element_rect(fill="#f4fbfd", color=NA),
    panel.background = element_rect(fill="#f4fbfd", color=NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color="#dce9ee"),
    plot.title = element_text(face="bold", size=13, color="#2c3e50"),
    axis.text = element_text(color="#5a6b73", size=10),
    legend.background = element_rect(fill="#f4fbfd", color=NA)
  )

fmt_brl <- function(x) {
  paste0("R$ ", formatC(x, format="f", digits=2, big.mark=".", decimal.mark=","))
}

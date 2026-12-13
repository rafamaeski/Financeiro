# =============================================================================
#  MINHAS FINANÇAS — App Shiny de gestão financeira pessoal
#  Abas: Dashboard | Lançamentos | Contas divididas (Sara) | Investimentos
#
#  Estrutura: global.R + ui.R + server.R (deploy no Posit Connect Cloud via GitHub)
#  Rodar localmente: shiny::runApp("caminho/da/pasta")
# =============================================================================

library(shiny)
library(bslib)
library(DT)
library(plotly)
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

## ── Persistencia: Supabase/Postgres (producao) ou .rds local (dev) ──────
# No Connect Cloud, configure estas variaveis em Settings > Environment Variables:
#   SUPABASE_HOST, SUPABASE_PORT, SUPABASE_DB, SUPABASE_USER, SUPABASE_PASSWORD
# Se essas variaveis nao existirem (ex: rodando localmente com runApp()),
# o app usa os arquivos .rds locais (pasta "dados") automaticamente.
#
# Tabelas usadas no Supabase (se nao existirem, sao criadas no 1o salvamento):
#   fin_lancamentos, fin_investimentos
USA_SUPABASE <- nzchar(Sys.getenv("SUPABASE_HOST")) && nzchar(Sys.getenv("SUPABASE_PASSWORD"))

TAB_LANC <- "fin_lancamentos"
TAB_INV  <- "fin_investimentos"

DIR_DADOS <- file.path(getwd(), "dados")
if (!USA_SUPABASE) dir.create(DIR_DADOS, showWarnings = FALSE)
ARQ_LANC <- file.path(DIR_DADOS, "lancamentos.rds")
ARQ_INV  <- file.path(DIR_DADOS, "investimentos.rds")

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

SUBCATEGORIAS <- list(
  "Básico" = c("Moradia", "Saúde", "Transporte", "Alimentação"),
  "Extras" = c("Comprinhas", "Presente", "Viagem", "Lazer", "Outros")
)
TIPOS_RECEITA  <- c("Receita fixa", "Receita eventual")
FORMAS_DESPESA <- c("Débito", "Crédito - cartão", "Crédito - terceiros", "Conta fixa", "Despesa fixa")
FORMAS_FIXAS   <- c("Conta fixa", "Despesa fixa")   # repetem por N meses
GRUPOS_SARA    <- c("Casa", "Cartão/demais compras")
# Gastos só de referência: ficam fora do saldo, receitas, despesas e contas divididas
REFERENCIAS    <- c("Ticket alimentação", "Cartão do papi")
CORES_REF      <- c("Ticket alimentação" = "#c9a227", "Cartão do papi" = "#2e5e3a")  # mostarda / verde escuro

## Paleta do app (mesma do script anterior): azul / ciano / cinza-azulado /
## cinza-arroxeado, com verde e vermelho para receita x despesa.
COR_REC   <- "#3fae6a"
COR_DESP  <- "#d1495b"
COR_SALDO <- "#3f5f7a"
COR_BAS   <- "#2e86ab"
COR_EXT   <- "#9b8aa3"
CORES_SUBCAT <- c(
  "Moradia" = "#2e86ab", "Alimentação" = "#5aa9c4", "Transporte" = "#4fc3d9",
  "Saúde" = "#6b7f99", "Comprinhas" = "#8a9bb0", "Presente" = "#9b8aa3",
  "Viagem" = "#705f78", "Lazer" = "#7eb8d4", "Outros" = "#a8a2ad"
)
PALETA_INV <- c("#2e86ab", "#4fc3d9", "#6b7f99", "#9b8aa3", "#a8a2ad",
                "#5aa9c4", "#705f78", "#3f5f7a")

TEMA_APP <- bs_theme(
  version = 5, bootswatch = "flatly",
  primary = "#3f5f7a", secondary = "#7a6f8a",
  success = "#3fae6a", danger = "#d1495b", info = "#4fc3d9",
  base_font = font_google("Inter"), heading_font = font_google("Inter")
)

# -----------------------------------------------------------------------------
# Funções auxiliares
# -----------------------------------------------------------------------------
lanc_vazio <- function() data.frame(
  id = character(), grupo = character(), data = as.Date(character()),
  mes = character(), tipo = character(), forma = character(),
  cartao = character(), descricao = character(), categoria = character(),
  subcategoria = character(), valor = numeric(), parcela = character(),
  dividido = logical(), grupo_sara = character(), pct_sara = numeric(),
  valor_sara = numeric(), valor_meu = numeric(), referencia = character(),
  vencimento = as.Date(character()),   # crédito: data de vencimento da parcela
  stringsAsFactors = FALSE
)

inv_vazio <- function() data.frame(
  id = character(), data = as.Date(character()), investimento = character(),
  movimento = character(), valor = numeric(), obs = character(),
  stringsAsFactors = FALSE
)

# Garante colunas e tipos iguais ao modelo (o banco devolve tipos diferentes)
padronizar <- function(df, modelo) {
  if (is.null(df) || !nrow(df)) return(modelo)
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  for (col in names(modelo)) {
    x <- if (col %in% names(df)) df[[col]] else NA
    df[[col]] <- switch(class(modelo[[col]])[1],
      Date    = as.Date(x),
      logical = as.logical(x),
      numeric = as.numeric(x),
      { x <- as.character(x); x[is.na(x)] <- ""; x }
    )
  }
  rownames(df) <- NULL
  df[, names(modelo), drop = FALSE]
}

# Le uma tabela. Retorna NULL se houver erro de conexao (para nao sobrescrever
# o banco com uma tabela vazia por engano).
ler_tabela <- function(tabela, arq, modelo) {
  if (!USA_SUPABASE) {
    return(if (file.exists(arq)) padronizar(readRDS(arq), modelo) else modelo)
  }
  tryCatch({
    con <- conectar_db()
    on.exit(dbDisconnect(con))
    if (dbExistsTable(con, tabela)) padronizar(dbReadTable(con, tabela), modelo) else modelo
  }, error = function(e) {
    message("Erro ao ler ", tabela, ": ", conditionMessage(e))
    NULL
  })
}

# Grava a tabela inteira (apaga e reinsere dentro de uma transacao).
escrever_tabela <- function(con, tabela, df) {
  dbWithTransaction(con, {
    if (dbExistsTable(con, tabela)) {
      # cria no banco as colunas novas do app (ex.: "referencia") que ainda nao existem
      novas <- setdiff(names(df), dbListFields(con, tabela))
      for (col in novas) {
        dbExecute(con, paste("ALTER TABLE", dbQuoteIdentifier(con, tabela),
                             "ADD COLUMN", dbQuoteIdentifier(con, col), dbDataType(con, df[[col]])))
      }
      dbExecute(con, paste("DELETE FROM", dbQuoteIdentifier(con, tabela)))
    } else {
      dbCreateTable(con, tabela, df)
      # bloqueia acesso pela API publica do Supabase (o app conecta direto e nao e afetado)
      dbExecute(con, paste("ALTER TABLE", dbQuoteIdentifier(con, tabela), "ENABLE ROW LEVEL SECURITY"))
    }
    if (nrow(df)) dbAppendTable(con, tabela, df)
  })
}

gravar_tabela <- function(df, tabela, arq) {
  if (!USA_SUPABASE) { saveRDS(df, arq); return(invisible(TRUE)) }
  tryCatch({
    con <- conectar_db()
    on.exit(dbDisconnect(con))
    escrever_tabela(con, tabela, df)
    invisible(TRUE)
  }, error = function(e) {
    showNotification(paste("Erro ao salvar no Supabase:", conditionMessage(e)),
                     type = "error", duration = NULL)
    invisible(FALSE)
  })
}

carregar_lanc <- function() ler_tabela(TAB_LANC, ARQ_LANC, lanc_vazio())
carregar_inv  <- function() ler_tabela(TAB_INV, ARQ_INV, inv_vazio())
salvar_lanc   <- function(df) gravar_tabela(df, TAB_LANC, ARQ_LANC)
salvar_inv    <- function(df) gravar_tabela(df, TAB_INV, ARQ_INV)
novo_id  <- function() paste0(format(Sys.time(), "%Y%m%d%H%M%S"), sample(1000:9999, 1))

brl <- function(x) {
  x[is.na(x)] <- 0
  paste0("R$ ", formatC(round(x, 2), format = "f", digits = 2,
                        big.mark = ".", decimal.mark = ","))
}

MESES_ABREV <- c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun",
                 "Jul", "Ago", "Set", "Out", "Nov", "Dez")
mes_label <- function(m) {
  if (!length(m)) return(character(0))
  paste0(MESES_ABREV[as.integer(substr(m, 6, 7))], "/", substr(m, 1, 4))
}

# soma n meses a um mês "AAAA-MM" (vetorizado em n)
mes_add <- function(mes, n) {
  a <- as.integer(substr(mes, 1, 4))
  m <- as.integer(substr(mes, 6, 7)) - 1 + n
  sprintf("%04d-%02d", a + m %/% 12, m %% 12 + 1)
}

# data com o dia informado dentro de um mês "AAAA-MM" (dia 31 vira o último dia do mês)
venc_data <- function(mes, dia) {
  ini <- as.Date(paste0(mes, "-01"))
  ult <- as.integer(format(as.Date(paste0(mes_add(mes, 1), "-01")) - 1, "%d"))
  ini + pmin(as.integer(dia), ult) - 1
}

mes_atual <- function() format(Sys.Date(), "%Y-%m")

# "todos": só até o mês atual (parcelas e repetições futuras ficam de fora)
filtra_mes <- function(df, m, ate_hoje = FALSE) {
  if (is.null(m) || m == "todos") {
    if (ate_hoje) df[df$mes <= mes_atual(), , drop = FALSE] else df
  } else df[df$mes == m, , drop = FALSE]
}

DT_PT <- list(
  search = "Buscar:", lengthMenu = "Mostrar _MENU_", info = "_START_–_END_ de _TOTAL_",
  infoEmpty = "0 registros", infoFiltered = "(filtrado de _MAX_)",
  zeroRecords = "Nenhum registro encontrado", emptyTable = "Nenhum registro",
  paginate = list(first = "Primeira", last = "Última", `next` = "Próxima", previous = "Anterior"),
  buttons = list(copy = "Copiar tabela", copyTitle = "Copiado!",
                 copySuccess = list(`_` = "%d linhas copiadas", `1` = "1 linha copiada"))
)

tabela_dt <- function(df, moeda = NULL, selecao = "none", botoes = FALSE, n = 10) {
  dom <- if (botoes) "Bfrtip" else "frtip"
  dt <- datatable(
    df, rownames = FALSE, selection = selecao,
    extensions = if (botoes) "Buttons" else character(0),
    options = list(
      language = DT_PT, pageLength = n, dom = dom, scrollX = TRUE,
      buttons = if (botoes) list(list(extend = "copy", text = "Copiar tabela")) else NULL
    )
  )
  if (length(moeda)) dt <- formatCurrency(dt, moeda, "R$ ", mark = ".", dec.mark = ",")
  dt
}

layout_plot <- function(p, ...) {
  p |>
    layout(separators = ",.", margin = list(t = 10, b = 10, l = 10, r = 10),
           legend = list(orientation = "h", y = -0.15), ...) |>
    config(displayModeBar = FALSE)
}

# JavaScript: copiar texto da mensagem
JS <- r"(
function copiarFallback(txt){
  var ta = document.createElement('textarea');
  ta.value = txt; ta.style.position = 'fixed'; ta.style.opacity = '0';
  document.body.appendChild(ta); ta.select(); document.execCommand('copy');
  document.body.removeChild(ta);
}
function copiarTexto(id, btn){
  var txt = document.getElementById(id).innerText;
  var feito = function(){
    var original = btn.innerHTML; btn.innerHTML = 'Copiado!';
    setTimeout(function(){ btn.innerHTML = original; }, 1500);
  };
  if (navigator.clipboard && window.isSecureContext) {
    navigator.clipboard.writeText(txt).then(feito, function(){ copiarFallback(txt); feito(); });
  } else { copiarFallback(txt); feito(); }
}
)"

CSS <- "
.navbar .nav-link.active, .navbar .nav-link.show { color: #0d3350 !important; font-weight: 700; }
/* quadros de valores (value boxes) mais baixos e compactos */
.bslib-value-box { min-height: 0 !important; height: auto !important; }
.bslib-value-box .value-box-grid { min-height: 0 !important; }
.bslib-value-box .value-box-area { padding: .45rem 1rem !important; }
.bslib-value-box .value-box-title { font-size: .85rem; margin-bottom: 0; }
.bslib-value-box .value-box-value { font-size: 1.35rem; white-space: nowrap; margin-bottom: 0; }
.bslib-value-box .value-box-showcase { max-width: 56px; padding: .45rem 0 .45rem 1rem !important; }
.bslib-value-box .value-box-showcase i, .bslib-value-box .value-box-showcase svg {
  font-size: 1.3rem !important; height: 1.3rem !important; width: auto !important; max-height: 1.3rem !important;
}
.barra-acoes { flex: 0 0 auto; }
.barra-acoes .form-group { margin-bottom: 0; }
.card-header .form-group { margin-bottom: 0; }
.card-header { display: flex; justify-content: space-between; align-items: center; gap: .5rem; }
#whats_txt { white-space: pre-wrap; background: #f4fbf6; border: 1px solid #cfe9d8;
             font-family: inherit; font-size: .95rem; max-height: 420px; overflow-y: auto; }
.preview-box { background: #f6f8fa; border-radius: .4rem; padding: .6rem .8rem;
               font-size: .9rem; margin-bottom: .8rem; }
"

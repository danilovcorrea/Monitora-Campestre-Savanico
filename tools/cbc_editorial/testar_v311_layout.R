# Prova focal da projeção editorial, sem executar ou alterar produtos de uma UC.
args <- commandArgs(TRUE)
stopifnot(length(args) == 1L, file.exists(args[[1L]]))
suppressPackageStartupMessages(library(data.table))
suppressPackageStartupMessages(library(ggplot2))
e <- new.env(parent = globalenv())
nomes <- c("monitora_v311_faceta_serie", "monitora_v311_segmentos_serie",
  "monitora_v311_tabelas_compactas", "monitora_v311_resumo_ne_epoca",
  "monitora_v308_evidencia_manifestos", "monitora_v308_evidencia_publicar",
  "monitora_v305_figura_evidencia", "monitora_v308_falhar_paginas",
  "monitora_v308_caminho_evidencia", "monitora_v308_ler_paginas_evidencia")
for (x in parse(args[[1L]], encoding = "UTF-8")) {
  if (is.call(x) && identical(x[[1L]], as.name("<-")) &&
      as.character(x[[2L]])[1L] %in% nomes) eval(x, e)
}
stopifnot(all(nomes %in% ls(e)))

# Modelo misto: uma formação com série descontínua e outra com um único ano.
d <- data.table(Formação = c(rep("Campestre", 4), "Savânica"),
  Categoria = "Nativas", ANO = c(2022, 2023, 2025, 2026, 2026), valor = 1:5)
q <- e$monitora_v311_segmentos_serie(d)
stopifnot(nrow(q) == 4, identical(q$bloco_serie, c(1L, 1L, 2L, 2L)), nrow(d) == 5)
p <- ggplot(d, aes(ANO, valor)) + geom_point() + e$monitora_v311_faceta_serie(d) +
  scale_x_continuous(breaks = 2022:2026)
b <- ggplot_build(p)
stopifnot(length(b$layout$panel_params) == 2,
  as.numeric(na.omit(b$layout$panel_params[[2L]]$x$breaks)) == 2026,
  !e$monitora_v311_faceta_serie(d[Formação == "Campestre"])$params$free$x)

# Constantes são transferidas a uma nota explícita, mantendo zeros e valores.
md <- c("<!-- monitora-tabela estado-atual incluida -->", "", "Table: Estado", "",
  "|Formação |Métrica |Valor |", "|:--------|:-------|:----:|",
  "|Campestre|Cobertura|0|", "|Campestre|Cobertura|3|", "", "Nota")
y <- e$monitora_v311_tabelas_compactas(md)
stopifnot("|Valor |" %in% y, "|0|" %in% y, "|3|" %in% y,
  any(grepl("Formação: Campestre; Métrica: Cobertura", y, fixed = TRUE)))
md[8L] <- "|Savânica|Cobertura|3|"
y <- e$monitora_v311_tabelas_compactas(md)
stopifnot(any(grepl("Savânica", y, fixed = TRUE)),
  any(grepl("Métrica: Cobertura", y, fixed = TRUE)),
  any(grepl("Formação", y[grepl("^\\|", y)][1L], fixed = TRUE)))

# Só um painel inteiramente NE é resumido. A estimativa finita, ainda que zero,
# permanece representada, com sua chave e as informações originais intactas.
z <- data.table(painel = c("Associação", "Associação", "Sensibilidade"),
  serie = c("Global", "Global", "Referência 2023–2025"),
  linha = c("Campestre · Herbáceas", "Campestre · Lenhosas", "Campestre · Herbáceas"),
  motivo = c("NE: série curta", "NE: série curta", "Calculado"),
  n = c("1 ano; 19 UAs", "1 ano; 19 UAs", "19 UAs"),
  estimativa = c(NA_real_, NA_real_, 0), inferior = c(NA_real_, NA_real_, -1),
  superior = c(NA_real_, NA_real_, 1))
res <- e$monitora_v311_resumo_ne_epoca(z)
stopifnot(nrow(res$dados) == 1L, identical(res$dados$estimativa, 0), nrow(z) == 3L,
  all(vapply(c("Herbáceas", "Lenhosas", "1 ano; 19 UAs", "NE: série curta"),
    function(x) any(grepl(x, res$linhas, fixed = TRUE)), logical(1L))))

# A compactação física não altera o identificador/célula ou o gate do manifesto.
root <- tempfile("v311_layout_"); dir.create(root)
dir.create(file.path(root, "figuras")); a <- file.path(root, "figuras", "ev.png")
dado <- data.table(Formação = "Campestre", Indicador = "Nativas", Periodo = "2025-2026",
  classe_periodo_label = "Inconclusivo", rotulo_celula = "0,1 p.p. [-0,5;0,7]\nn=5; q=0,992\nLB IND")
e$monitora_v305_figura_evidencia(dado, "Evidência — teste", a,
  c(Inconclusivo = "#BDBDBD"), function(x, padrao) padrao)
info <- e$monitora_v308_ler_paginas_evidencia(a, root)
stopifnot(nrow(info$celulas) == 1L, all(info$paginas$fit), info$paginas$altura_pol < 8,
  identical(info$celulas$rotulo_celula, dado$rotulo_celula))
cat("PASS v3.0.11 layout: lacunas, formação, tabela, NE e evidência física.\n")

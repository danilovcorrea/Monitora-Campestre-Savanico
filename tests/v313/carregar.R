# Ler definicoes da candidata sem executar o fluxo principal.
library(data.table)
setDTthreads(1L)
carregar <- function(script) {
  L <- readLines(script,encoding="UTF-8")
  stopifnot(length(parse(text=L)) > 0L)
  defi <- function(nome) {
    i <- which(startsWith(L,paste0(nome," <- function(")))
    if(length(i)!=1L)stop(nome)
    j <- min(which(seq_along(L)>i & L=="}"))
    eval(parse(text=L[i:j]),.GlobalEnv)
  }
  inicio <- which(startsWith(L,"MONITORA_STAT_VERBOSE <-"))
  fim <- which(startsWith(L,"monitora_stat_simbolo_editorial <-"))
  stopifnot(length(inicio)==1L,length(fim)==1L)
  eval(parse(text=L[inicio:(fim-1L)]),.GlobalEnv)
  for (nm in unique(c(sub(" <- function\\(.*$","",grep("^monitora_stat_(boot|perm)_[a-z_]+ <- function\\(",L,value=TRUE)),
     paste0("monitora_stat_", c("simbolo_editorial","derivar_semente","ativar_semente","controlar_recursos_execucao",
     "definir_iteracoes_efetivas","calcular_p_permutacao_pareada","calcular_p_permutacao_multivariada_pareada",
     "calcular_ic_bootstrap","calcular_ic_bootstrap_composicao","classificar_mudanca_categoria",
     "comparar_anos_consecutivos","comparar_composicao_anos_consecutivos","comparar_linha_base",
     "comparar_composicao_linha_base","schema_mudanca_linha_base","schema_composicao_linha_base",
     "padronizar_matriz_linhas","calcular_distancia_bray_media","ordenar_pares_material")),
     "monitora_plot_editorial_pares_anos","monitora_editorial_testar_pareado_periodo_categoria",
     "monitora_relatorios_analiticos_epoca_familia_comum"))) defi(nm)
}
monitora_progresso_loop_configurar <- monitora_progresso_loop_avancar <- function(...) NULL


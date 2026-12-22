"""Flexão determinística da narrativa sobre o M2 congelado na r03.

Altera apenas formatação textual de contagens e a descrição do esforço
de uma campanha. As classes, valores, chaves, cálculos e dados são preservados.
"""
from apresentacao import replace_once


QUANTIDADE = '''monitora_v311_flexao_quantidade <- function(n, singular, plural) {
  paste(n, ifelse(!is.na(n) & n == 1L, singular, plural))
}

'''


CLASSES_R03 = '''monitora_v306_classes <- function(d,col) {
  if(!nrow(d))return('sem resultados disponíveis')
  labs<-c(aumento='aumentos',reducao='reduções',estabilidade_equivalente='estabilidade/equivalência',inconclusivo='inconclusivos',pares_insuficientes='pares insuficientes',mudanca_composicao='mudanças de composição',estabilidade_composicional='estabilidade composicional')
  v<-as.character(d[[col]]);v[is.na(v)|!nzchar(v)]<-'sem classificação';t<-table(v);nome<-ifelse(names(t)%in%names(labs),labs[names(t)],names(t))
  paste(paste(as.integer(t),nome),collapse='; ')
}'''


CLASSES_NOVAS = '''monitora_v306_classes <- function(d,col) {
  if (!nrow(d)) return("sem resultados disponíveis")
  singular <- c(aumento="aumento", reducao="redução",
    estabilidade_equivalente="resultado de estabilidade/equivalência",
    inconclusivo="resultado inconclusivo", pares_insuficientes="resultado com pares insuficientes",
    mudanca_composicao="mudança de composição",
    estabilidade_composicional="resultado de estabilidade composicional",
    `sem classificação`="resultado sem classificação")
  plural <- c(aumento="aumentos", reducao="reduções",
    estabilidade_equivalente="resultados de estabilidade/equivalência",
    inconclusivo="resultados inconclusivos", pares_insuficientes="resultados com pares insuficientes",
    mudanca_composicao="mudanças de composição",
    estabilidade_composicional="resultados de estabilidade composicional",
    `sem classificação`="resultados sem classificação")
  v <- as.character(d[[col]])
  v[is.na(v) | !nzchar(v)] <- "sem classificação"
  t <- table(v)
  n <- as.integer(t)
  nome <- names(t)
  conhecido <- nome %in% names(singular)
  nome[conhecido] <- ifelse(n[conhecido] == 1L,
    singular[nome[conhecido]], plural[nome[conhecido]])
  paste(paste(n, nome), collapse="; ")
}'''


ESFORCO_R03 = """  if(length(i)&&nrow(z)){data.table::setorder(z,ANO);t<-paste0('Na ',monitora_v306_ref(x[i[1]]),', o esforço observado reúne ',length(unique(z$ANO)),' anos: ',monitora_v306_anos(z$ANO),'. O número anual de UAs variou de ',min(z$n_UAs_amostradas),' a ',max(z$n_UAs_amostradas),'; foram ',z$n_UAs_amostradas[1],' no primeiro ano e ',tail(z$n_UAs_amostradas,1),' no último.')"""


ESFORCO_NOVO = '''  if(length(i)&&nrow(z)){
    data.table::setorder(z,ANO)
    n_anos <- length(unique(z$ANO))
    t <- if(n_anos == 1L) {
      paste0("Na ",monitora_v306_ref(x[i[1]]),", o esforço observado corresponde a uma única campanha (",
        monitora_v306_anos(z$ANO),"), com ",
        monitora_v311_flexao_quantidade(z$n_UAs_amostradas[1L],"UA amostrada","UAs amostradas"),".")
    } else {
      paste0("Na ",monitora_v306_ref(x[i[1]]),", o esforço observado reúne ",n_anos," anos: ",
        monitora_v306_anos(z$ANO),". O número anual de UAs variou de ",min(z$n_UAs_amostradas),
        " a ",max(z$n_UAs_amostradas),"; foram ",z$n_UAs_amostradas[1],
        " no primeiro ano e ",tail(z$n_UAs_amostradas,1)," no último.")
    }'''


RESUMO_R03 = '''      "Nas comparações pareadas de cobertura e proporção relativa, foram classificados ",
      sum(evid$classe_mudanca == "aumento", na.rm = TRUE), " aumentos, ",
      sum(evid$classe_mudanca == "reducao", na.rm = TRUE), " reduções e ",
      sum(evid$classe_mudanca == "estabilidade_equivalente", na.rm = TRUE),
      " de estabilidade/equivalência, ",
      sum(evid$classe_mudanca == "inconclusivo", na.rm = TRUE), " inconclusivos e ",
      sum(evid$classe_mudanca == "pares_insuficientes", na.rm = TRUE), " com pares insuficientes."'''


RESUMO_NOVO = '''      "Nas comparações pareadas de cobertura e proporção relativa, foram classificados ",
      monitora_v311_flexao_quantidade(sum(evid$classe_mudanca == "aumento", na.rm = TRUE), "aumento", "aumentos"), ", ",
      monitora_v311_flexao_quantidade(sum(evid$classe_mudanca == "reducao", na.rm = TRUE), "redução", "reduções"), ", ",
      monitora_v311_flexao_quantidade(sum(evid$classe_mudanca == "estabilidade_equivalente", na.rm = TRUE),
        "resultado de estabilidade/equivalência", "resultados de estabilidade/equivalência"), ", ",
      monitora_v311_flexao_quantidade(sum(evid$classe_mudanca == "inconclusivo", na.rm = TRUE),
        "resultado inconclusivo", "resultados inconclusivos"), " e ",
      monitora_v311_flexao_quantidade(sum(evid$classe_mudanca == "pares_insuficientes", na.rm = TRUE),
        "resultado com pares insuficientes", "resultados com pares insuficientes"), "."'''


def apply(module: str) -> str:
    """Aplica mudanças editoriais em âncoras únicas do M2 r03."""
    module = replace_once(module,
        "monitora_v306_series <- function(p,g,metricas) {",
        QUANTIDADE + "monitora_v306_series <- function(p,g,metricas) {")
    module = replace_once(module, CLASSES_R03, CLASSES_NOVAS)
    module = replace_once(module, ESFORCO_R03, ESFORCO_NOVO)
    module = replace_once(module, RESUMO_R03, RESUMO_NOVO)

    substituicoes = [
        (
            '" (",b$n1," UAs, único ano com média disponível para o componente)"',
            '" (",monitora_v311_flexao_quantidade(b$n1,"UA","UAs"),", único ano com média disponível para o componente)"',
        ),
        (
            '" (",b$n1," UAs) para ",num(b$v2)',
            '" (",monitora_v311_flexao_quantidade(b$n1,"UA","UAs"),") para ",num(b$v2)',
        ),
        (
            '"% em ",b$fim," (",b$n2," UAs), diferença descritiva de "',
            '"% em ",b$fim," (",monitora_v311_flexao_quantidade(b$n2,"UA","UAs"),"), diferença descritiva de "',
        ),
        (
            'paste(paste0(a$UAs, " UAs — ", a[["Classe de continuidade"]]), collapse = ", ")',
            'paste(paste0(monitora_v311_flexao_quantidade(a$UAs,"UA","UAs"), " — ", a[["Classe de continuidade"]]), collapse = ", ")',
        ),
        (
            "z$n_UAs_entrantes[1],' UAs aparecem no primeiro ano observado ('",
            "monitora_v311_flexao_quantidade(z$n_UAs_entrantes[1],'UA aparece','UAs aparecem'),' no primeiro ano observado ('",
        ),
        (
            "paste(paste0(b$ANO,': ',b$n_UAs_entrantes,' UAs'),collapse='; ')",
            "paste(paste0(b$ANO,': ',monitora_v311_flexao_quantidade(b$n_UAs_entrantes,'UA','UAs')),collapse='; ')",
        ),
        (
            "paste(paste0(a$Ano,' — ',a$UAs,' UAs'),collapse='; ')",
            "paste(paste0(a$Ano,' — ',monitora_v311_flexao_quantidade(a$UAs,'UA','UAs')),collapse='; ')",
        ),
        (
            "num(a$media_cobertura),'% (',a$n_UAs,' UAs)'",
            "num(a$media_cobertura),'% (',monitora_v311_flexao_quantidade(a$n_UAs,'UA','UAs'),')'",
        ),
        (
            'anos[[1L]], "**, com **", esforco_max, " UAs amostradas** e **",',
            'anos[[1L]], "**, com **", monitora_v311_flexao_quantidade(esforco_max,"UA amostrada","UAs amostradas"), "** e **",',
        ),
        (
            '", com **", n_uas_fisicas, " UAs físicas** e **",',
            '", com **", monitora_v311_flexao_quantidade(n_uas_fisicas,"UA física","UAs físicas"), "** e **",',
        ),
        (
            'paste0("O esforço foi de ", esforco_min, " UAs em todas as campanhas.")',
            'paste0("O esforço foi de ", monitora_v311_flexao_quantidade(esforco_min,"UA","UAs"), " em todas as campanhas.")',
        ),
        (
            '"A campanha de ", anos[[1L]], " incluiu **", esforco_max,\n      " UAs amostradas**.',
            '"A campanha de ", anos[[1L]], " incluiu **",\n      monitora_v311_flexao_quantidade(esforco_max,"UA amostrada","UAs amostradas"), "**.',
        ),
        (
            'paste0("- A campanha de ", anos[[1L]], " incluiu ", esforco_max, " UAs;',
            'paste0("- A campanha de ", anos[[1L]], " incluiu ", monitora_v311_flexao_quantidade(esforco_max,"UA","UAs"), ";',
        ),
        (
            'paste0("- O esforço foi de ", esforco_min, " UAs em todas as campanhas;',
            'paste0("- O esforço foi de ", monitora_v311_flexao_quantidade(esforco_min,"UA","UAs"), " em todas as campanhas;',
        ),
    ]
    for old, new in substituicoes:
        module = replace_once(module, old, new)
    return module

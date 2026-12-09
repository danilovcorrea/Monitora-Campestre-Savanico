"""Revisões de redação e projeção documental acordadas pelo CBC."""


def apply(module: str) -> str:
    """Aplique as revisões ao bloco de relatórios da v3.0.8 pública."""
    for old, new in _REVISOES:
        found = module.count(old)
        if found != 1:
            raise ValueError(f"Âncora editorial divergente ({found}): {old[:100]}")
        module = module.replace(old, new, 1)
    return module


_REVISOES = (
    # A hipótese da matriz acompanha a evidência de cada recorte (parecer CBC A16).
    (
        "Mudança do balanço estrutural; aumento lenhoso com redução herbácea em UAs repetidas é compatível com adensamento lenhoso.",
        "Balanço entre herbáceas e lenhosas. A interpretação segue a métrica, a formação e a direção de cada resultado da tabela.",
    ),
    (
        "Pulso fenológico, déficit hídrico, efeito de fogo, herbivoria ou outro dano são hipóteses alternativas.",
        "A causa da ocorrência de plantas secas ou mortas permanece indeterminada. Fenologia, disponibilidade hídrica, fogo e herbivoria são hipóteses a verificar.",
    ),
    (
        "Aumento de contatos com solo ou rochas; o protocolo não permite separar ambos nem diagnosticar desertificação isoladamente.",
        "Cobertura da categoria conjunta de solo exposto ou rochas. A interpretação do padrão requer distinguir essas superfícies em campo.",
    ),
    (
        "Priorizar investigação de adensamento ou abertura; não prescrever fogo apenas pelo contraste.",
        "Conferir a estrutura da vegetação nas UAs e o histórico de manejo antes de avaliar intervenções.",
    ),
    # Flexão depois da padronização editorial de termos.
    (
        "'Calendário concentrado'='Amostragens concentradas','calendário concentrado'='amostragens concentradas',",
        "'Calendário concentrado'='Amostragem concentrada','calendário concentrado'='amostragem concentrada',",
    ),
    (
        "'O época de amostragem'='A época de amostragem',",
        "'O época de amostragem observado'='A época de amostragem observada','O época de amostragem'='A época de amostragem',",
    ),
    (
        "intervalo de confiança de 95% por bootstrap e ajuste FDR-BH.",
        "intervalo de confiança de 95% por bootstrap e FDR-BH.",
    ),
    (
        'paste0(anos," anos disponíveis; ajuste global requer 6")',
        'paste0(anos,if (anos == 1L) " ano disponível" else " anos disponíveis","; ajuste global requer 6")',
    ),
    # Escopo, unidade, denominadores e leitura dos contrastes.
    (
        "Categorias e formas podem coexistir no mesmo ponto. O registro de campo é uma observação de contato, não uma medida de biomassa.",
        "Categorias e formas podem coexistir no mesmo ponto. Solo exposto ou rochas é uma categoria exclusiva, registrada somente sem outro contato classificável. O registro de campo documenta o contato. Massa, umidade e continuidade de combustível requerem outras medidas.",
    ),
    (
        "O projeto de amostragem é específico da UC: define perguntas prioritárias, áreas campestres e savânicas elegíveis, capacidade operacional, grade e aleatorização dos pontos, prioridades e alternativas, época de amostragem e critérios de validação do desenho em campo.",
        "O projeto de amostragem de cada unidade de conservação (UC) define perguntas prioritárias, áreas campestres e savânicas elegíveis, capacidade operacional, grade e aleatorização dos pontos, prioridades e alternativas, época de amostragem e critérios de validação do desenho em campo.",
    ),
    (
        "Prevê-se distância mínima de 100 m entre UAs e recomenda-se esforço mínimo de 24 UAs representativas das formações elegíveis. O esforço de cada UC depende das perguntas, da extensão elegível e da capacidade operacional; 24 não é limiar universal de suficiência estatística.",
        "O protocolo prevê afastamento mínimo de 100 m entre transectos na implantação e esforço mínimo de 24 UAs no projeto de cada UC, preferencialmente 12 por formação quando ambas são elegíveis. As necessidades do projeto e o suporte para cada comparação dependem do recorte. Na primeira implantação, o protocolo permite ajustar o marco inicial em até 10 m nas condições previstas. A época planejada e os ajustes de campo devem ser conferidos no projeto da UC e na documentação da campanha.",
    ),
    (
        "Cobertura é a frequência de pontos com presença: cada ponto conta uma vez por indicador, embora possa contribuir para vários indicadores. Nas estatísticas principais, o denominador é 101 por UA. Nos módulos fogo e clima, a descrição usa os pontos com observação válida e informa o denominador; seus testes exigem 101 pontos completos. Observação ausente não comprova ausência do indicador. Contagem de registros de formas pode superar a de pontos com presença.",
        "A cobertura (%) de um indicador é 100 vezes a contagem de posições distintas com ocorrência, dividida pelo denominador. Para uma UA completa nas estatísticas principais, o denominador é 101. Nas descrições por fogo e clima, são usados os pontos com observação válida e o denominador correspondente. Zero observado requer um indicador avaliável. Observação ausente e inaplicabilidade são registradas separadamente. Várias formas no mesmo ponto podem gerar mais registros que posições com ocorrência.",
    ),
    (
        "Proporção relativa divide a contagem de cada componente pelo total das categorias ou formas do grupo. Nas tabelas de estado, agrega-se o conjunto amostrado; nas séries, calcula-se primeiro a proporção por UA e depois sua média. Essas operações podem produzir valores diferentes. A estrutura herbácea–lenhosa inclui vegetação viva nativa e exótica; material seco/morto tem indicador próprio.",
        "A proporção relativa divide a contagem de cada componente pelo total dos registros no grupo, quando esse total é positivo. Nas tabelas de estado, agrega-se o conjunto amostrado. Nas séries, calcula-se primeiro a proporção por UA e depois a média entre UAs. As duas agregações podem produzir valores diferentes. A estrutura herbácea–lenhosa inclui apenas vegetação viva nativa e exótica. Vegetação seca ou morta e material botânico em decomposição têm indicadores próprios.",
    ),
    (
        "Mínimo operacional não garante poder: com cinco pares, p bilateral exato mínimo é 0,0625, antes do ajuste. IC degenerado não mede incerteza ecológica nula.",
        "Com cinco pares, o valor de p bilateral exato mínimo é 0,0625 antes do ajuste. Esse limiar operacional limita o teste. Um intervalo de confiança degenerado exige cautela quanto à incerteza ecológica.",
    ),
    (
        '''    paste0(
    "A linha de base acumulada anterior exige pelo menos ",
    cfg("baseline_min_anos"),
    " anos anteriores. Estabilidade/equivalência é uma conclusão específica; ausência de significância, isoladamente, é inconclusiva."
    ),''',
        '''    if (isTRUE(tem_serie_temporal)) paste0(
    "Para comparar com a linha de base acumulada, cada UA precisa ter pelo menos ",
    cfg("baseline_min_anos", "2"),
    " anos anteriores elegíveis para o indicador e o recorte analisados, conforme as seções gerais r04 (§6.2). ",
    "A referência de cada UA é a média de seus anos anteriores elegíveis. ",
    "A comparação com a campanha anterior tem seu próprio conjunto de pares. ",
    "Convergência indica concordância entre as direções de mudança, e divergência indica direções opostas. ",
    "Pares insuficientes e resultado inconclusivo não sustentam uma conclusão de estabilidade ou equivalência."
    ) else "Uma campanha permite descrever o estado observado. A comparação com uma linha de base acumulada temporal não se aplica.",''',
    ),
    (
        "Comparação com média acumulada dos anos anteriores da mesma UA, com mínimo de anos explícito.",
        "Média dos anos anteriores elegíveis da mesma UA, com mínimo de anos por UA antes do pareamento.",
    ),
    (
        "A unidade analítica é a UA. O inventário de esforço conta os pontos efetivamente registrados; o denominador da cobertura principal é 101. Nos módulos externos, denominadores observados e critérios de completude são auditados separadamente.",
        "A unidade das comparações de vegetação é a unidade amostral (UA). O inventário de esforço conta os pontos registrados. Na cobertura principal, a UA completa tem 101 posições. Os módulos complementares documentam denominadores observados e critérios de completude.",
    ),
    (
        "A tabela apresenta uma seleção editorial determinística. A classificação vem do produto estatístico e a consistência informa se a linha de base acumulada confirmou a direção; os resultados completos permanecem nos produtos técnicos.",
        "A tabela seleciona achados por indicador, métrica, formação e período. A classificação vem do produto estatístico. Quando há mudança direcional nos dois contrastes, a linha de base pode confirmar ou contrariar a direção. Indisponibilidade e inconclusão permanecem explícitas. Os resultados completos constam nos produtos técnicos.",
    ),
    (
        "A análise de composição complementa, mas não substitui, a leitura dos indicadores individuais. Uma distância elevada com resultado inconclusivo é um sinal a investigar, não mudança demonstrada.",
        "A composição conjunta complementa a leitura dos indicadores individuais. A distância de Hellinger aqui apresentada é a distância euclidiana entre centroides das composições transformadas pela raiz. Bray–Curtis resume as dissimilaridades entre as composições de cada par. São medidas com escalas e interpretações distintas. O teste pareado avalia a mudança de composição e o valor de q registra o ajuste por comparações múltiplas. Uma distância elevada com resultado inconclusivo orienta investigação.",
    ),
    # Esforço e continuidade. A apresentação é derivada das trajetórias observadas.
    (
        '''  tabela_continuidade <- esforco_obj$continuidade[, .(
    \x60Classe de continuidade\x60 = classe_continuidade_label,
    UAs = .N
  ), by = classe_continuidade_label][, classe_continuidade_label := NULL]''',
        '  tabela_continuidade <- monitora_cbc_tabela_continuidade(esforco_obj$continuidade, esforco_total$ANO)',
    ),
    (
        'recomendacao = "Recompor e manter um painel estável de UAs repetidas entre campanhas.",\n    fundamento = "O esforço anual variou de forma relevante, reduzindo pares e comparabilidade temporal."',
        'recomendacao = "Verificar entradas, ausências e retornos de UAs antes de decidir se o painel precisa de recomposição.",\n    fundamento = "A variação do total anual descreve a amplitude do esforço. Avalie a retenção e os pares elegíveis de cada contraste para interpretar a continuidade."',
    ),
    (
        "O painel amostral aumentou ao longo da série. A tabela separa entrada, retenção, ausência e retorno de UAs; os testes de mudança continuam baseados nas UAs comuns a cada comparação.",
        "O total amostrado aumentou em pelo menos uma transição entre campanhas observadas. A tabela separa primeira amostragem, retenção, ausência e retorno. Os testes de mudança usam as UAs elegíveis comuns à comparação.",
    ),
    (
        "A ampliação do esforço é preservada como parte do desenho, sem excluir os anos iniciais nem tratar UAs acrescentadas como se fossem pareadas retroativamente.",
        "Os totais por campanha preservam os anos iniciais, a entrada de UAs e seus retornos. A primeira observação de uma UA passa a integrar as comparações nas campanhas em que há pares elegíveis.",
    ),
    (
        'Os testes de mudança usam as UAs elegíveis comuns à comparação.",\n    "Entrantes são UAs observadas pela primeira vez no ano; retidas já estavam no ano anterior; ausentes deixam de ser observadas; retornantes reaparecem após ausência."',
        'Os testes de mudança usam as UAs elegíveis comuns à comparação.",\n    "Entrantes são UAs observadas pela primeira vez. Retidas constam também da campanha anterior observada. Ausentes estavam na campanha anterior observada e não foram registradas na atual. Retornantes reaparecem após ausência."',
    ),
    (
        'componente descritivo associado à composição do painel.",\n    "Entrantes são UAs observadas pela primeira vez no ano; retidas já estavam no ano anterior; ausentes deixam de ser observadas; retornantes reaparecem após ausência."',
        'componente descritivo associado à composição do painel.",\n    "Entrantes são UAs observadas pela primeira vez. Retidas constam também da campanha anterior observada. Ausentes estavam na campanha anterior observada e não foram registradas na atual. Retornantes reaparecem após ausência."',
    ),
    # Emissão por métrica, estado e presença.
    (
        '  estado_exoticas <- tabela_estado_nucleo(cob_exot, prop_exot, "Forma de vida exótica", Inf)',
        '''  estado_exoticas <- tabela_estado_nucleo(cob_exot, prop_exot, "Forma de vida exótica", Inf)
  nota_exotica_unica <- character()
  col_exoticas <- c("ANO", "form_veg", "categoria", "categoria_label", "n", "prop")
  if (nrow(estado_exoticas) && all(col_exoticas %in% names(prop_exot))) {
    ano_estado_exoticas <- estado_exoticas[["Campanha (ano)"]][[1L]]
    exo_positivas <- prop_exot[
      suppressWarnings(as.integer(as.character(ANO))) == ano_estado_exoticas &
      is.finite(n) & n > 0 & !is.na(form_veg) & nzchar(form_veg)
    ]
    exo_unicas <- exo_positivas[, if (data.table::uniqueN(categoria) == 1L &&
      !anyNA(categoria) && all(is.finite(prop)) && all(abs(prop - 1) < 1e-10)) {
      .(forma = monitora_relatorios_analiticos_rotulo_categoria(categoria[1L], categoria_label[1L]))
    }, by = form_veg]
    if (nrow(exo_unicas)) nota_exotica_unica <- paste0(
      monitora_relatorio_rotulo_formacao(exo_unicas$form_veg, TRUE),
      " (", ano_estado_exoticas, "): ", exo_unicas$forma,
      " corresponde a 100% dos registros de formas de vida exóticas no recorte com denominador positivo. ",
      "A tabela apresenta separadamente a cobertura."
    )
  }''',
    ),
    (
        "UAs em que o indicador não foi observado permanecem no cálculo com valor zero; portanto, essa coluna não representa o número de UAs com presença.",
        "UAs com zero observado para um indicador avaliável entram no cálculo. Observações indisponíveis permanecem distintas do zero. A coluna informa o total incluído, que pode ser maior que o número de UAs com ocorrência.",
    ),
    (
        "As tabelas exibem somente categorias com ao menos um registro na campanha e formação apresentadas; ",
        "As tabelas se referem às categorias, campanhas e formações identificadas no próprio quadro. ",
    ),
    (
        "Cobertura mede frequência absoluta de contatos; proporção relativa descreve o balanço composicional. Nenhum vetor de mudança é atribuído como causa apenas por coincidência temporal ou espacial.",
        "Cobertura mede a frequência de posições com ocorrência. Proporção relativa descreve a participação de cada componente no grupo. Uma coincidência temporal ou espacial orienta a investigação de causas.",
    ),
    (
        "Cobertura dos componentes herbáceo e lenhoso vivos; seca/morta é excluída deste contraste.",
        "Cobertura dos componentes herbáceo e lenhoso vivos. Plantas secas ou mortas pertencem a um indicador próprio.",
    ),
    (
        '    if (nrow(estado_exoticas)) monitora_relatorios_analiticos_kable(estado_exoticas, id="exoticas") else "Não houve forma de vida exótica com valor analítico disponível no estado mais recente.",',
        '    if (nrow(estado_exoticas)) monitora_relatorios_analiticos_kable(estado_exoticas, id="exoticas") else "O estado mais recente não tem valor analítico para as formas de vida exóticas. Consulte o indicador geral de exóticas e o detalhamento do instrumento para distinguir zero observado de informação indisponível.",\n    nota_exotica_unica,',
    ),
    (
        "Presença, aumento de cobertura e invasão são estados distintos. A investigação deve combinar espécie, primeira detecção, ocupação de UAs, persistência, novas UAs, abundância e histórico de controle; baixa cobertura pode ainda representar alta prioridade operacional em foco recente.",
        "A identificação de espécie, a primeira detecção, a persistência e a ocupação de UAs ajudam a interpretar as ocorrências registradas. A avaliação de invasão considera também estabelecimento, expansão e impactos. O projeto da UC orienta o registro e a investigação em campo.",
    ),
    (
        "O detalhamento tem população e início próprios, definidos pela disponibilidade do instrumento. Não é uma continuação do subtipo homônimo a partir dos anos históricos sem discriminação.",
        "O detalhamento de cada fração depende dos campos aplicados e preenchidos na coleta. Séries históricas que registraram apenas a categoria geral têm comparabilidade nesse nível de agregação.",
    ),
    (
        "Material em decomposição pode refletir produtividade, fenologia, umidade, inundação, fogo ou manejo e não equivale a impacto negativo nem a carga de combustível medida. Como o protocolo agrega solo nu e rochas, alterações desse indicador requerem inspeção de campo e medidas independentes antes de discutir erosão, compactação ou desertificação.",
        "Material em decomposição pode refletir produtividade, fenologia, umidade, inundação, fogo ou manejo. Sua cobertura documenta a ocorrência nas posições amostradas. Massa, umidade e continuidade de combustível são propriedades distintas. Como o protocolo agrega solo exposto e rochas, alterações nesse indicador requerem inspeção de campo e medidas independentes para avaliar erosão, compactação ou desertificação.",
    ),
    # Fogo e clima. O corpo conserva a fonte e os denominadores pertinentes.
    (
        '''". Aquisição do snapshot: ",fonte$manifesto$adquirido_utc,". Cache fixo; renovar com MONITORA_OPCAO_ATUALIZAR_DADOS_FOGO=S, preservando a versão anterior. Das "''',
        '''". A consulta utilizada está registrada em fogo_fonte_snapshot.csv. Das "''',
    ),
    (
        "A precipitação, a temperatura, a umidade relativa e o vento são associados à cobertura vegetal por campanha, preservando a formação. A seção complementa o calendário de amostragem e o histórico de fogo. Não estima causalidade nem substitui observações meteorológicas locais.",
        "Quando há dados para associação, os quadros climáticos detalham precipitação, temperatura e umidade relativa por formação. O vento faz parte dos parâmetros consultados e pode aparecer nos produtos descritivos quando há dados válidos. O modelo ajustado, quando estimável, usa as anomalias de precipitação, temperatura e umidade relativa. A interpretação é associativa e deve considerar observações meteorológicas locais quando disponíveis.",
    ),
    (
        "Os indicadores vegetacionais são presença em pontos distintos efetivamente observados: plantas nativas, exóticas, vegetação seca/morta, material botânico (categoria geral) e solo/rochas. Coexistem e não precisam somar 100%.",
        "A cobertura dos indicadores usa posições distintas efetivamente observadas para plantas nativas e exóticas, vegetação seca ou morta, material botânico e solo exposto ou rochas. Há contatos coexistentes nas categorias vegetais. Solo exposto ou rochas é exclusivo. A soma das coberturas pode ultrapassar 100%.",
    ),
    (
        "Esse número de combinações não é o tamanho amostral independente. Snapshot: %s.\",nrow(aud),sum(aud$elegivel_clima),sum(!aud$elegivel_clima),nrow(g),data.table::uniqueN(datas),fonte$id)",
        "Esse número de combinações descreve a grade consultada. A proveniência consta nos produtos de auditoria de clima.\",nrow(aud),sum(aud$elegivel_clima),sum(!aud$elegivel_clima),nrow(g),data.table::uniqueN(datas))",
    ),
)

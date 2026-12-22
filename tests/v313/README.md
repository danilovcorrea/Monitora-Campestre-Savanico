# Testes da correção estatística

Na pasta tests/v313 execute o teste de sinais, intervalos, diagnósticos, calendários e material.

    Rscript --vanilla testes.R ../../monitora_campsav_alvo_global_v3.0.13.R

Na raiz do repositório, execute as verificações comparativas.

    Rscript --vanilla tests/v313/provar_coorte.R
    Rscript --vanilla tests/v313/visitas9.R
    Rscript --vanilla tests/test_v309_renomeacao_ua.R . monitora_campsav_alvo_global_v3.0.13.R
    Rscript --vanilla tests/test_v308_evidencia_paginacao.R monitora_campsav_alvo_global_v3.0.13.R

O teste de integração também confere referências, conteúdo Word, manifestos e rejeição de dados alterados.

    Rscript --vanilla tests/test_v308_integracao_figuras.R monitora_campsav_alvo_global_v3.0.13.R

O teste de linha de base desta versão valida por nome os campos históricos e confere separadamente as novas colunas de precisão. As campanhas repetidas no mesmo ano não elevam o número de anos elegíveis. A regra para material botânico distingue observação válida de zero e ausência de instrumento elegível. O roteiro antigo da v3.0.9 continua associado ao esquema e às funções da versão para a qual foi criado.

Os ensaios usam séries artificiais e carregam definições sem acionar o fluxo principal. Os testes de versões anteriores mantêm os contratos originais. Os testes desta pasta conferem as colunas originais por nome e as novas colunas de precisão em separado.

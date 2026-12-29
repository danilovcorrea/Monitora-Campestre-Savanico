# Testes sintéticos da versão 3.0.14

Os ensaios usam dados fictícios. Execute os comandos na raiz do repositório, com R em ambiente UTF-8 e os pacotes utilizados pelo script já instalados. O código carrega as definições da versão indicada e cria as entradas de teste em uma pasta temporária do R. Não é necessário fornecer dados de campo.

```sh
Rscript --vanilla tests/v314/testes.R monitora_campsav_alvo_global_v3.0.14.R
Rscript --vanilla tests/v314/visitas9.R monitora_campsav_alvo_global_v3.0.14.R
```

O primeiro teste verifica as 15 categorias, a cobertura e a proporção relativa, as contagens e as presenças por componente, a preservação de registros e o limite da exceção por ponto e campanha. Também exige a rejeição de 18 entradas inválidas e a correspondência da auditoria com os pontos simulados.

O teste de visitas reproduz o contrato da v3.0.13 com a versão e a identificação de compilação atuais. A versão histórica 3.0.9 é a referência para o calendário misto. O teste verifica a mensagem de erro dessa referência em inglês.

## Compatibilidade

Para repetir os controles de coorte, renomeação de unidade amostral, paginação e figuras, use os testes preexistentes com o nome do script atual.

```sh
Rscript --vanilla tests/v313/provar_coorte.R monitora_campsav_alvo_global_v3.0.14.R
Rscript --vanilla tests/test_v309_renomeacao_ua.R . monitora_campsav_alvo_global_v3.0.14.R
Rscript --vanilla tests/test_v308_evidencia_paginacao.R monitora_campsav_alvo_global_v3.0.14.R
Rscript --vanilla tests/test_v308_integracao_figuras.R monitora_campsav_alvo_global_v3.0.14.R
```

Na pasta `tests/v313`, o controle anual testa as comparações pareadas, a linha de base, a composição e o tratamento do material botânico.

```sh
Rscript --vanilla testes.R ../../monitora_campsav_alvo_global_v3.0.14.R
```

Esses resultados complementam a conferência dos produtos de cada rodada. A aprovação de um lote real depende da integridade dos insumos, das chaves e das justificativas de campo.

## Uso do ZIP

Os dois ensaios iniciais podem ser repetidos na pasta extraída do ZIP. O script 3.0.9 acompanha os testes como referência histórica. Para as rodadas, selecione a versão 3.0.14. Os testes complementares de compatibilidade exigem o repositório completo.

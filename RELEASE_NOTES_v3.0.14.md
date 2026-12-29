# v3.0.14 — Componentes herbáceo e lenhoso

A versão 3.0.14 explicita as 15 categorias de plantas vasculares nos indicadores de herbáceas e lenhosas. Permite aplicar exceções documentadas por ponto de interceptação a trepadeiras nativas vivas. A regra padrão permanece ativa quando não há um lote de exceções.

## O que muda nos resultados

Os relatórios analíticos sintético e detalhado identificam as sete categorias do componente herbáceo e as oito do lenhoso, distinguem cobertura de proporção relativa e descrevem o tratamento das exceções. A convenção analítica admite variações no hábito das plantas. A cobertura do componente lenhoso, isoladamente, é insuficiente para demonstrar adensamento.

A opção `MONITORA_EXCECOES_HL` aplica um lote privado de transferências de L para H. A execução confere as chaves e as evidências, conserva a resposta original e recalcula a presença de cada componente no ponto. A soma dos registros H e L é preservada. Os resultados derivados, inclusive contrastes temporais, podem mudar. Examine o arquivo de auditoria e a interpretação de cada produto antes de substituir resultados anteriores.

## Instalação e conferência

Use uma nova pasta e preserve o histórico das rodadas. O ZIP específico da release inclui o script, o guia da versão, a documentação do lote e os testes sintéticos. O manual geral da v3.0.8 acompanha a distribuição para as operações básicas. A configuração do novo recurso está em `docs/COMPONENTES_HL_v314.md`.

As verificações incluem os ensaios de comparação anual, coorte, estrutura, figuras, paginação, renomeação e visitas. Consulte o registro `docs/VALIDACAO_PUBLICACAO_v314.json` e as instruções em `tests/v314/README.md`. Os dados de monitoramento e os lotes privados não acompanham a distribuição.

SHA-256 do script `monitora_campsav_alvo_global_v3.0.14.R`

`ceaa41044fa518dc1cb0bcd3609df4074919c77c8ee21439033befe73ee3068c`

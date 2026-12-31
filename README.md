# Credit Intelligence — Análise Comparativa de Score (Score Interno vs. Bureau)
<p align="justify">
  
## Apresentação e visão geral

Aplicação interativa desenvolvida em **R e Shiny** (`credit_score_interno_bureau_profissional_2.R`) para comparar o desempenho de um score de crédito baseado em sinais internos de relacionamento com um score tradicional de bureau e com uma combinação híbrida entre ambos. O projeto utiliza uma base sintética de 2.500 clientes em um ambiente demonstrativo, sem dependência de dados externos ou bases proprietárias.


## Demonstração

▶ Assistir ao vídeo de demonstração (MP4)


https://github.com/user-attachments/assets/fa631467-8f9f-4dff-b435-0da33da3f6b5


## Problema de negócio abordado

Decisões de crédito baseadas exclusivamente em scores externos de bureau podem apresentar ruído ou perda de sensibilidade em relação ao histórico real de relacionamento do cliente com a empresa. Na prática, isso tende a gerar dois efeitos indesejados: recusar clientes com bom comportamento interno (perda de receita/base ativa) ou aprovar perfis com sinais internos frágeis (exposição à inadimplência).

## Objetivo da solução

Fornecer uma interface analítica para explorar o ganho marginal de um modelo de score interno frente ao bureau tradicional, avaliar a separação entre adimplentes e inadimplentes e simular decisões individuais sob diferentes cortes e pesos de ponderação.


## Metodologia e abordagem analítica

* **Base sintética:** geração reprodutível (`set.seed(2026)`) de 2.500 registros (`CL-00001` a `CL-02500`) com variáveis latentes de risco, sinais de relacionamento (`tempo_casa_meses`, `freq_compras_6m`, `ticket_medio`, `atraso_interno_d`, `uso_app_pct`), `score_bureau` (escala 300–900) e indicador binário de inadimplência (`default_flag`).


* **Modelagem interna:** ajuste de regressão logística (`glm(..., family = binomial())`) utilizando transformações `log1p()` para tempo de casa e ticket médio, frequência de compras, atraso interno e engajamento no aplicativo; a probabilidade estimada (`pd_interno`) é convertida para a escala 300–900 (`score_interno`).


* **Score híbrido e regras de aprovação:** cálculo de `score_hibrido` por média ponderada controlada pelo usuário (`peso_blend`), com aprovação individual por corte (`corte_bureau`, `corte_interno`) e aprovação híbrida comparada à média dos dois cortes.


* **Avaliação discriminatória:** função `calcular_curva_roc()` com 51 quantis de corte para obter taxas de verdadeiros e falsos positivos (TPR/FPR), estatística KS máxima e AUC aproximada pela regra do trapézio.


## Funcionalidades implementadas

* **Painel de controle lateral:** ajuste reativo de `corte_bureau`, `corte_interno` e `peso_blend`.

* **Visão Executiva:** cartões de indicadores (`Aprovação (Híbrido)`, `Inadimplência (Só Bureau)`, `Inadimplência (Híbrido)` e `Ganho de KS vs Bureau`), gráfico de taxa de inadimplência por decil (`D1` a `D10`) e distribuição por quadrantes (`Resgatados`, `Bloqueados`, `Aprovados em ambos` e `Reprovados em ambos`).

* **Poder de Discriminação:** curva ROC comparativa (Bureau, Interno, Híbrido e linha aleatória) com tabela de AUC e KS.


* **Simulador de Cliente:** controles individuais de perfil e score de bureau para comparar decisões (`Aprovado`/`Negado`) e scores em gráfico de barras.


## Aplicações práticas e apoio à tomada de decisão

* **Calibração de políticas de crédito:** apoio a comitês de risco e analytics para testar sensibilidade de aprovação e inadimplência antes de alterar cortes em produção.


* **Estratégias de retenção e recuperação de carteira:** identificação exploratória de clientes com score externo baixo e bom comportamento interno (*resgatados*).


* **Potencial aplicação (não implementada no código):** integração com bases reais de bureau, pipelines de validação temporal *out-of-time*/*out-of-sample*, calibração regulatória (como provisões contábeis) e exportação de decisões em lote.

## Como executar o projeto

1. Abra o arquivo `credit_score_interno_bureau_profissional_2.R` no RStudio, VS Code ou terminal R.


2. Garanta conexão com a internet na primeira execução caso o `pacman` precise instalar pacotes ou carregar fontes do Google (`font_google("Inter")`).


3. Execute o script para iniciar o aplicativo Shiny local (`shinyApp(ui, server)`).


## Considerações e limitações metodológicas

* Os dados são 100% sintéticos e a `pd_interno` é ajustada e avaliada sobre a mesma base simulada (`dados_credito`), sem divisão explícita de treino/teste no código.


* O cálculo de AUC utiliza aproximação por trapézio sobre quantis empíricos, adequado para visualização demonstrativa, mas não substitui validação estatística formal.


* **Stack:** R, Shiny, `bslib`, `highcharter`, `dplyr`, `tidyr` e `tibble`.


</p>

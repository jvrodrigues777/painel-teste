construir_aba_metodo <- function() {
  tabPanel("Método e cobertura", value = "metodo", icon = icon("sliders-h"),
    hero("INTERPRETAÇÃO DOS RESULTADOS", "Método e cobertura", "Critérios usados nos comparativos disponíveis nesta etapa."),
    fluidRow(
      column(4, panel("TKU", "Trabalho de transporte",
        p("Os níveis geral, modo, grupo, produto e modo × grupo são desagregações independentes. O total vem da linha geral de cada cenário."))),
      column(4, panel("Portos e ferrovias", "Movimentação nos pontos",
        p("Os volumes mantêm os pontos e sentidos da prévia. TOTAL portuário é excluído. Associações ferroviárias conjuntas são mantidas sem dividir o volume entre empresas."))),
      column(4, panel("Comparações", "Dados ausentes e base zero",
        p("A ausência de dado é preservada. Com referência zero e valor positivo, a leitura é Novo fluxo e a variação percentual fica sem valor.")))
    ),
    panel("Auditoria do TKU", "Links e somas de conferência das versões selecionadas.", DT::DTOutput("auditoria_tabela")),
    panel("Pendências ferroviárias", "Contagem dos registros recebidos com volume positivo e sentido pendente.", DT::DTOutput("pendencias_tabela")),
    div(class = "insight", "A aba Portos agrupa os resultados por complexo portuário e inclui a referência ANTAQ 2023. O detalhamento identifica os pontos associados e pendentes. As diferenças com a ANTAQ usam a cobertura comum das versões selecionadas. Confirme o ano das matrizes antes de interpretar a diferença como erro de calibração. Ferrovias usa a rede completa GTYPE = 2 e a malha independente do SAFF para os fluxos de 2023, com auditoria de caminhos, distâncias e geometrias. TU por link representa carga em passagem; não é somado como TU único transportado.")
  )
}

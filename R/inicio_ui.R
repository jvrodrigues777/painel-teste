construir_aba_inicio <- function(cadastro, selecionados, referencia) {
  escolhas <- setNames(cadastro$cenario_id, cadastro$nome)

  tabPanel("Início", value = "inicio", icon = icon("th-large"),
    div(class = "inicio-shell",

      div(class = "inicio-intro",
        div(class = "inicio-intro-main",
          div(class = "eyebrow-home", "PAINEL COMPARATIVO · PNL 2050"),
          h2("Visão executiva dos cenários"),
          p("Compare as versões selecionadas e acompanhe, em uma única visão, os principais efeitos sobre trabalho de transporte, custos e configuração dos cenários.")
        ),
        div(class = "inicio-reference-card",
          div(class = "mini-label", "REFERÊNCIA ATUAL"),
          uiOutput("inicio_referencia"),
          div(class = "ref-detail", "As diferenças das demais abas usam esta versão como base.")
        )
      ),

      div(class = "inicio-controls",
        div(class = "inicio-controls-title",
          div(
            h3("Comparação de cenários"),
            p("Defina as versões da análise e a referência utilizada nas diferenças.")
          )
        ),
        fluidRow(
          column(7,
            selectizeInput("cenarios", "Versões para analisar", escolhas,
              selected = selecionados, multiple = TRUE,
              options = list(plugins = list("remove_button"),
                placeholder = "Selecione uma ou mais versões"))
          ),
          column(3,
            selectInput("referencia", "Referência para as diferenças",
              choices = escolhas[cadastro$cenario_id %in% selecionados],
              selected = referencia)
          ),
          column(2,
            div(class = "inicio-update-wrap",
              actionButton("recarregar", "Atualizar", icon = icon("refresh"),
                class = "btn btn-default")
            )
          )
        )
      ),

      uiOutput("inicio_resultados"),

      div(class = "inicio-section-title",
        h3("Perfil dos cenários"),
        p("Principais características declaradas para cada versão selecionada.")
      ),
      uiOutput("descritivos"),

      div(class = "inicio-caracteristicas-rodada", style = "width:100%;min-width:0;",
        panel("Característica da rodada",
          "Matriz e fatores de intervenção das rodadas cadastradas.",
          DT::DTOutput("cadastro_tabela")
        )
      )
    )
  )
}

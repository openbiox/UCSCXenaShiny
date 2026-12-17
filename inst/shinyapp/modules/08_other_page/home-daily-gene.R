ui.home_daily_gene <- function(id) {
  ns <- NS(id)
  tagList(
    # h3("Daily Gene", icon = "dice", align = "center"),
    fluidRow(
      column(6, #offset = 1,
        uiOutput(ns("gene_tip")),

        fluidRow(
          column(12, align = "center",
            actionBttn(
               inputId = ns("change_gene"),
               label = "Sample another one", 
               style = "bordered",
               color = "primary",
               icon = icon("dice"),
               size = "sm"
            )
          )
        )
      ),
      column(6, #offset = 2,
        uiOutput(ns("gene_cancer"))
      )
    ),
    # fluidRow(
    #   column(8, offset = 2,
    #     uiOutput(ns("gene_cancer"))
    #   )
    # ),
  )
}





server.home_daily_gene <- function(input, output, session) {
  ns <- session$ns

  gene_sp = reactive({
    tcga_gene = tcga_id.list[["Gene"]]
    seed = if (is.null(input$change_gene) || input$change_gene == 0) {
      as.integer(format(Sys.Date(), "%Y%m%d"))
    } else {
      as.integer(Sys.time())
    }
    withr::with_seed(seed, sample(tcga_gene, size = 1))
  })

  gene_data = reactive({
    data.list = get_pancan_gene_value(gene_sp(), norm = "tpm")
    data = if (is.null(data.list)) NULL else data.list$expression
    shiny::validate(
      need(!is.null(data) && any(is.finite(data)),
           "Sorry, no valid value for the sampling gene. Please click the button again.")
    )
    data = data.frame(value = data) %>%
      tibble::rownames_to_column("sample") %>%
      dplyr::inner_join(tcga_gtex) %>%
      dplyr::mutate(
        tissue = as.character(tissue),
        type2 = factor(type2, levels = c("tumor", "normal"))
      ) %>%
      dplyr::filter(is.finite(value), !is.na(tissue), !is.na(type2))
    shiny::validate(need(nrow(data) > 0, "No matched samples are available for this gene."))
    data
  })

  stat_res = reactive({
    stat_res = .daily_gene_stats(gene_data())
    shiny::validate(
      need(nrow(stat_res) > 0 && is.finite(stat_res$p[1]),
           "No cancer type has both tumor and normal samples for this gene.")
    )
    stat_res
  })

  plot_data = reactive({
    data = dplyr::filter(gene_data(), tissue == stat_res()$tissue[1])
    shiny::validate(
      need(all(c("tumor", "normal") %in% data$type2),
           "The selected cancer type does not contain both tumor and normal samples.")
    )
    data
  })

  output$box_plot = renderPlotly({
    p = ggpubr::ggboxplot(plot_data(), x = "type2", y = "value",
                          fill = "type2", color = "black", width = 0.5,
                          palette = "aaas") +
      ggplot2::xlab(paste0("TCGA-", stat_res()$tissue[1])) +
      ggplot2::ylab("log2(TPM + 0.001) (TCGA+GTEx)") +
      ggplot2::theme(
        legend.position = "none",
        text = ggplot2::element_text(size = 12)
      )
    subtitle_txt = paste0("Wilcoxon, p=", formatC(stat_res()$p[1], format = "e", digits = 2))
    plotly::ggplotly(p) %>%
      plotly::layout(
        title = list(text = paste0(gene_sp(), '<br>', '<sup>', subtitle_txt, '</sup>'),
                     font = list(size = 18)),
        xaxis = list(font = list(size = 15)),
        yaxis = list(font = list(size = 10))
      )
  })

  output$gene_cancer = renderUI(plotlyOutput(ns("box_plot"), height = "220px"))

  output$gene_tip = renderUI({
    shiny::validate(need(nrow(stat_res()) > 0, "No comparison is available for this gene."))

    tcga_link = "https://gdc.cancer.gov/resources-tcga-users/tcga-code-tables/tcga-study-abbreviations"
    gc_link = paste0("https://www.genecards.org/cgi-bin/carddisp.pl?gene=", gene_sp())
    pm_link = paste0("https://pubmed.ncbi.nlm.nih.gov/?term=%28", gene_sp(), "%29+AND+%28cancer%29")
    tagList(
      tags$ul(
        tags$li(gene_sp(), " is most differentially expressed in ",
                a(paste0("TCGA-", stat_res()$tissue[1]), href = tcga_link), ".",
                style = "font-size: 16px;"),
        tags$li("Explore its pan-cancer feature in right panel.", style = "font-size: 16px;"),
        tags$li("Search more about the gene in ",
                a("GeneCards", href = gc_link), " or ",
                a("PubMed", href = pm_link), ".",
                style = "font-size: 16px;")
      )
    )
  })
}

.daily_gene_stats <- function(data) {
  groups = split(data, data$tissue)
  stat_res = lapply(groups, function(group) {
    if (!all(c("tumor", "normal") %in% group$type2)) {
      return(data.frame(tissue = group$tissue[1], p = NA_real_))
    }
    ggpubr::compare_means(
      value ~ type2, data = group, method = "wilcox.test",
      group.by = "tissue"
    )
  })
  dplyr::bind_rows(stat_res) %>%
    dplyr::arrange(p) %>%
    dplyr::select(tissue, p)
}



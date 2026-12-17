test_that("the footer does not load an external visit tracker", {
  footer_env = new.env(parent = asNamespace("shiny"))
  sys.source(system.file("shinyapp/ui/footer.R", package = "UCSCXenaShiny"), envir = footer_env)
  footer = as.character(footer_env$ui.footer())

  expect_false(any(grepl("clustrmaps", footer, fixed = TRUE)))
  expect_false(any(grepl("Visit tracker", footer, fixed = TRUE)))
  expect_true(any(grepl("Openbiox", footer, fixed = TRUE)))
})

test_that("MSigDB collections without subcategories omit the argument", {
  appdata_env = new.env(parent = asNamespace("UCSCXenaShiny"))
  identifier_types = c(
    "Gene", "Protein", "Transcript", "miRNA", "Purity", "Stem", "TMB", "MSI", "GI",
    "CIB", "CIB.ABS", "EPIC", "MCP", "Quant", "TIMER", "XCELL", "HM", "KEGG", "IOBR",
    "Clinical", "Promoter", "Fusion", "Muta"
  )
  appdata_env$load_data = function(name) {
    data.frame(L2 = identifier_types, L3 = paste0(identifier_types, "_id"))
  }
  appdata_env$msigdbr = function(species, category, subcategory = NULL) {
    expect_null(subcategory)
    data.frame(gs_name = "HALLMARK_ADIPOGENESIS", gene_symbol = "TP53")
  }
  sys.source(system.file("shinyapp/utils_appdata.R", package = "UCSCXenaShiny"), envir = appdata_env)
  msigdbr_types = appdata_env$msigdbr_types

  expect_true(is.na(msigdbr_types$gs_subcat[msigdbr_types$gs_cat == "H"]))
  expect_true(is.na(msigdbr_types$gs_subcat[msigdbr_types$gs_cat == "C1"]))
  expect_equal(msigdbr_types$gs_subcat2[msigdbr_types$gs_cat == "H"], "H")
  expect_equal(msigdbr_types$gs_subcat2[msigdbr_types$gs_cat == "C2" & msigdbr_types$gs_subcat == "CGP"], "CGP")

  query_msigdbr = get(".query_msigdbr", envir = appdata_env)
  result = query_msigdbr("H", NA_character_)

  expect_s3_class(result, "data.frame")
  expect_true("HALLMARK_ADIPOGENESIS" %in% result$gs_name)
  expect_null(query_msigdbr(character(), NA_character_))
})

test_that("invalid signatures fail safely without fetching data", {
  expect_warning(result <- query_molecule_value("dataset", "AHRR, + TP53"), "bad IDs or formula")
  expect_true(is.na(result))
})

test_that("valid signatures return their evaluated values", {
  package_env = asNamespace("UCSCXenaShiny")
  testthat::with_mocked_bindings(
    {
      result = query_molecule_value("dataset", "TP53 + 2 * KRAS - 1")
    },
    get_data = function(dataset, identifier, host) {
      c(sample1 = if (identifier == "TP53") 2 else 3, sample2 = if (identifier == "TP53") 4 else 5)
    },
    .package = "UCSCXenaShiny",
    .env = package_env
  )

  expect_equal(unname(result), c(7, 13))
  expect_equal(names(result), c("sample1", "sample2"))
})

test_that("Daily Gene statistics ignore incomplete comparisons", {
  source(system.file("shinyapp/modules/08_other_page/home-daily-gene.R", package = "UCSCXenaShiny"))
  data = data.frame(
    tissue = c(rep("ACC", 4), rep("BLCA", 2), rep("BRCA", 2), rep("CESC", 2)),
    type2 = factor(
      c("tumor", "tumor", "normal", "normal", "tumor", "tumor", "tumor", "normal", "normal", "normal"),
      levels = c("tumor", "normal")
    ),
    value = c(10, 12, 1, 2, 5, 6, 20, 21, 30, 31)
  )

  result = .daily_gene_stats(data)

  expect_equal(result$tissue[1], "ACC")
  expect_true(is.na(result$p[result$tissue == "BLCA"]))
  expect_true(is.na(result$p[result$tissue == "CESC"]))
})

test_that("Daily Gene retains low but valid expression values", {
  skip_if_not_installed("plotly")
  source(system.file("shinyapp/modules/08_other_page/home-daily-gene.R", package = "UCSCXenaShiny"))
  data = data.frame(
    type2 = factor(c("tumor", "normal"), levels = c("tumor", "normal")),
    value = c(-20, -19)
  )

  plot = ggpubr::ggboxplot(data, x = "type2", y = "value", fill = "type2",
                           color = "black", width = 0.5, palette = "aaas")
  result = plotly::ggplotly(plot)

  expect_s3_class(result, "plotly")
  expect_equal(length(result$x$data), 2)
  expect_equal(result$x$data[[1]]$y, -20)
})

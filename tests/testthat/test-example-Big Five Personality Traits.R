context("Example: Big Five Personality Traits")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("Correlation results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("Big Five Personality Traits.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspRegression::Correlation(
          data = NULL,
          version = "0.96.5",
          ci = TRUE,
          heatmapPlot = TRUE,
          scatterPlot = TRUE,
          scatterPlotDensity = TRUE,
          scatterPlotStatistic = TRUE,
          variables = ~ Neuroticism + Extraversion + Openness + Agreeableness + Conscientiousness))

  plotName <- results[["results"]][["corrPlot"]][["collection"]][["corrPlot_Agreeableness_Conscientiousness"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_agreeableness-vs-conscientiousness")

  plotName <- results[["results"]][["corrPlot"]][["collection"]][["corrPlot_Extraversion_Agreeableness"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_extraversion-vs-agreeableness")

  plotName <- results[["results"]][["corrPlot"]][["collection"]][["corrPlot_Extraversion_Conscientiousness"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-3_extraversion-vs-conscientiousness")

  plotName <- results[["results"]][["corrPlot"]][["collection"]][["corrPlot_Extraversion_Openness"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-4_extraversion-vs-openness")

  plotName <- results[["results"]][["corrPlot"]][["collection"]][["corrPlot_Neuroticism_Agreeableness"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-5_neuroticism-vs-agreeableness")

  plotName <- results[["results"]][["corrPlot"]][["collection"]][["corrPlot_Neuroticism_Conscientiousness"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-6_neuroticism-vs-conscientiousness")

  plotName <- results[["results"]][["corrPlot"]][["collection"]][["corrPlot_Neuroticism_Extraversion"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-7_neuroticism-vs-extraversion")

  plotName <- results[["results"]][["corrPlot"]][["collection"]][["corrPlot_Neuroticism_Openness"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-8_neuroticism-vs-openness")

  plotName <- results[["results"]][["corrPlot"]][["collection"]][["corrPlot_Openness_Agreeableness"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-9_openness-vs-agreeableness")

  plotName <- results[["results"]][["corrPlot"]][["collection"]][["corrPlot_Openness_Conscientiousness"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-10_openness-vs-conscientiousness")

  plotName <- results[["results"]][["heatmaps"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-11_pearson-s-r-heatmap")

  snapshotTableNode <- results[["results"]][["mainTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "main")

})


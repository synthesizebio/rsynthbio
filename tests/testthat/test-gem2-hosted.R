for (operation in c("predict-expression", "predict-expression-from-reference", "predict-metadata", "autoencode")) {
  for (modality in c("bulk", "sc")) {
    for (canonical in c(FALSE, TRUE)) {
      local({
        op <- operation; mod <- modality; canon <- canonical
        test_that(paste("ordinary GEM-2 call", op, mod, canon, "retains scientific results"), {
          row <- list(counts = c(16777217, 2), latents = list(generated = c(0.1, 0.2)))
          if (op == "predict-expression-from-reference") row$latents <- list(z_ref = 0.1, z_target = 0.2, z_displacement = 0.1)
          if (op == "predict-metadata") row <- list(
            predicted_metadata = list(tissue_ontology_id = "UBERON:0002107", age_years = NULL),
            classifier_probabilities = list(tissue_ontology_id = list("UBERON:0002107" = 0.75)),
            latents = list(encoded = c(0.3, 0.4)))
          if (op == "autoencode") row <- list(counts = c(16777217, 2), model_release_id = "qualified", vae_run_id = "same-vae")
          content <- list(outputs = list(row, row), gene_order = c("gene1", "gene2"), model_version = "qualified")
          # Match the ordinary HTTP JSON parsing path, including nested frames.
          content <- jsonlite::fromJSON(jsonlite::toJSON(content, auto_unbox = TRUE, null = "null", digits = NA), simplifyMatrix = FALSE)
          suffix <- switch(op, "predict-expression" = "baseline", "predict-expression-from-reference" = "reference-conditioning", "predict-metadata" = "predict-metadata", "autoencode" = "autoencode")
          model <- if (canon) "gem-2" else paste0("gem-2-", mod, "_", suffix)
          query <- if (canon) list(operation = op, inputs = list(modality = if (mod == "sc") "single-cell" else mod, items = list())) else list(inputs = list())
          fn <- predict_query
          start <- mockery::mock("id")
          mockery::stub(fn, "has_synthesize_token", function() TRUE)
          mockery::stub(fn, "start_model_query", start)
          mockery::stub(fn, "poll_model_query", function(...) list(status = "ready", payload = list(downloadUrl = "https://example.com/result")))
          mockery::stub(fn, "get_json", function(...) content)
          result <- fn(query, model_id = model, self_hosted = FALSE)
          expect_equal(mockery::mock_args(start)[[1]]$query$source, "rsynthbio")
          expect_equal(nrow(result$metadata), 2L)
          expect_equal(nrow(result$latents), 2L)
          if (op == "predict-metadata") {
            expect_equal(result$metadata$tissue_ontology_id, rep("UBERON:0002107", 2))
            expect_true(all(is.na(result$metadata$age_years)))
            expect_equal(result$classifier_probs$tissue_ontology_id[[1]], list("UBERON:0002107" = 0.75))
            expect_equal(dim(result$expression), c(2L, 0L))
          } else {
            expect_equal(as.numeric(result$expression[1, ]), c(16777217, 2))
            expect_equal(colnames(result$expression), c("gene1", "gene2"))
            if (op == "autoencode") {
              expect_equal(result$provenance$model_release_id, rep("qualified", 2))
              expect_equal(result$provenance$vae_run_id, rep("same-vae", 2))
            }
          }
        })
      })
    }
  }
}


test_that("GEM-2 retains nested molecule metadata in the formatted results", {
  molecules <- list(list(smiles = "CCO"), list(entity_ontology_id = "CHEMBL3261331"))
  row <- list(counts = c(16777217, 2), metadata = list(
    sample_type = "primary tissue", bioactive_entity_perturbations = molecules,
    gene_perturbations = list()), latents = list(generated = c(0.1, 0.2)))
  content <- jsonlite::fromJSON(jsonlite::toJSON(list(outputs = list(row, row),
    gene_order = c("gene1", "gene2")), auto_unbox = TRUE, digits = NA), simplifyMatrix = FALSE)
  result <- rsynthbio:::transform_gem2_output(content, "predict-expression")
  expect_equal(nrow(result$metadata), 2L)
  expect_equal(result$metadata$bioactive_entity_perturbations[[1]], molecules)
  expect_equal(result$metadata$bioactive_entity_perturbations[[2]], molecules)
  expect_equal(result$metadata$gene_perturbations[[1]], list())
  expect_equal(result$metadata$sample_type, rep("primary tissue", 2))
})

test_that("GEM-2 formatting preserves exact floating-point values in both JSON representations", {
  values <- c(pi, 1/3, -0.12345678901234566, .Machine$double.eps)
  row <- list(counts = c(16777217, 2), metadata = NULL,
              latents = list(z_target = values))
  nested <- data.frame(row.names = 1:2)
  nested$counts <- I(list(row$counts, row$counts))
  nested$metadata <- I(list(NULL, list(tissue = "liver")))
  nested$latents <- data.frame(z_target = I(list(values, values)))
  for (outputs in list(list(row, row), nested)) {
    content <- list(outputs = outputs, gene_order = c("gene1", "gene2"))
    before <- content
    result <- rsynthbio:::transform_gem2_output(content, "predict-expression-from-reference")
    expect_identical(result$latents$z_target[[1]], values)
    expect_identical(result$latents$z_target[[2]], values)
    expect_equal(nrow(result$metadata), 2L)
    expect_identical(as.numeric(result$expression[1, ]), row$counts)
    expect_identical(content, before)
  }
  row <- list(predicted_metadata = list(tissue_ontology_id = "UBERON:0002107", age_years = NULL),
              classifier_probabilities = list(tissue_ontology_id = list("UBERON:0002107" = 1/3)),
              latents = list(encoded = values))
  result <- rsynthbio:::transform_gem2_output(list(outputs = list(row), gene_order = c("gene1", "gene2")), "predict-metadata")
  expect_identical(result$latents$encoded[[1]], values)
  expect_identical(result$classifier_probs$tissue_ontology_id[[1]][[1]], 1/3)
})

test_that("GEM-2 metadata has exactly one sample_id column", {
  as_server_json <- function(content) {
    json <- jsonlite::toJSON(content, auto_unbox = TRUE, null = "null")
    jsonlite::fromJSON(json, simplifyMatrix = FALSE)
  }
  cases <- list(
    "predict-expression" = "metadata",
    "predict-metadata" = "predicted_metadata"
  )
  for (operation in names(cases)) {
    field <- cases[[operation]]
    rows <- lapply(c("s-1", "s-2"), function(id) {
      row <- list(counts = c(1, 2))
      row[[field]] <- list(sample_id = id, tissue = "liver")
      row
    })
    content <- as_server_json(list(outputs = rows, gene_order = c("g1", "g2")))
    result <- rsynthbio:::transform_gem2_output(content, operation)
    expect_equal(sum(colnames(result$metadata) == "sample_id"), 1)
    expect_false("sample_id.1" %in% colnames(result$metadata))
    expect_equal(result$metadata$sample_id, c("s-1", "s-2"))

    rows <- lapply(rows, function(row) {
      row[[field]]$sample_id <- NULL
      row
    })
    content <- as_server_json(list(outputs = rows, gene_order = c("g1", "g2")))
    result <- rsynthbio:::transform_gem2_output(content, operation)
    expect_equal(colnames(result$metadata)[1], "sample_id")
    expect_equal(result$metadata$sample_id, c("sample_1", "sample_2"))
  }
})

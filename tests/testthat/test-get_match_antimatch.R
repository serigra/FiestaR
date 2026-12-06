example <- load_example_data()
trait_cols <- c("Hipster", "Nerd", "Optimist", "Adventurer", "Dreamer")

expect_valid_pairing <- function(res, col) {
  partner <- res[[col]]
  expect_false(anyNA(partner))
  expect_true(all(partner %in% res$name))
  expect_false(any(partner == res$name))
  expect_false(anyDuplicated(partner) > 0)
  # Pairs are mutual: the partner of my partner is me
  expect_equal(partner[match(partner, res$name)], res$name)
}

test_that("every name gets exactly one match and one antimatch (even n)", {
  res <- get_match_antimatch(example, trait_cols)

  expect_equal(nrow(res), nrow(example))
  expect_valid_pairing(res, "match")
  expect_valid_pairing(res, "antimatch")
})

test_that("no person appears twice as match or as antimatch", {
  res <- get_match_antimatch(example, trait_cols)

  expect_equal(sort(res$match), sort(res$name))
  expect_equal(sort(res$antimatch), sort(res$name))
})

test_that("match and antimatch distances agree with the trait distances", {
  res <- get_match_antimatch(example, trait_cols)
  dist_mat <- as.matrix(dist(example[trait_cols]))
  rownames(dist_mat) <- colnames(dist_mat) <- example$Name

  expect_equal(res$match_distance,
               dist_mat[cbind(res$name, res$match)],
               ignore_attr = TRUE)
  expect_equal(res$antimatch_distance,
               dist_mat[cbind(res$name, res$antimatch)],
               ignore_attr = TRUE)
})

test_that("odd number of names warns and leaves exactly one unpaired name", {
  odd <- example[-nrow(example), ]

  expect_warning(
    res <- get_match_antimatch(odd, trait_cols),
    "uneven number of names"
  )

  expect_equal(sum(is.na(res$match)), 1)
  expect_equal(sum(is.na(res$antimatch)), 1)

  paired <- res[!is.na(res$match), ]
  expect_false(anyDuplicated(paired$match) > 0)
  expect_true(all(paired$match %in% res$name))
  expect_false(any(paired$match == paired$name))

  paired_anti <- res[!is.na(res$antimatch), ]
  expect_false(anyDuplicated(paired_anti$antimatch) > 0)
  expect_true(all(paired_anti$antimatch %in% res$name))
  expect_false(any(paired_anti$antimatch == paired_anti$name))
})

test_that("missing name column is an error", {
  no_name <- example
  names(no_name)[names(no_name) == "Name"] <- "Id"
  expect_error(get_match_antimatch(no_name, trait_cols), "'name' column")
})

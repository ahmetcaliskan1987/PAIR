test_that("fingerprint specification is versioned", {
  spec <- PAIR:::pair_fingerprint_spec()

  expect_identical(spec$version, 1L)
  expect_identical(spec$canonicalization_version, 1L)
  expect_identical(spec$algorithm, "sha256")
  expect_identical(unname(spec$prefixes[["data"]]), "PAIR-data")
})

test_that("SHA-256 primitive matches the empty-payload golden value", {
  expect_identical(
    PAIR:::pair_sha256(raw()),
    paste0(
      "e3b0c44298fc1c149afbf4c8996fb924",
      "27ae41e4649b934ca495991b7852b855"
    )
  )
})

test_that("fingerprint primitive accepts raw bytes only", {
  expect_error(
    PAIR:::pair_sha256("not raw"),
    "must be a raw vector"
  )
})

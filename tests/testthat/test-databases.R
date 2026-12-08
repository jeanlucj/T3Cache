test_that("every spelling of one database gives one partition", {
  expect_equal(t3_db_slug("T3/Oat"), "T3_Oat")
  expect_equal(t3_db_slug("T3 Oat"), "T3_Oat")
  expect_equal(t3_db_slug("t3_oat"), "T3_Oat")
  expect_equal(t3_db_slug("/T3//Oat/"), "T3_Oat")
  expect_equal(t3_db_slug("oat.triticeaetoolbox.org"), "T3_Oat")
  # The spelling the synonym-search tool uses for a sandbox, and BrAPI.R's.
  expect_equal(t3_db_slug("T3/Oat [SANDBOX]"), "T3_Oat_Sandbox")
  expect_equal(t3_db_slug("T3/Oat Sandbox"), "T3_Oat_Sandbox")
  # A sandbox is NOT the production database.
  expect_false(t3_db_slug("T3/Oat") == t3_db_slug("T3/Oat Sandbox"))
})

test_that("the slug is idempotent, so feeding one back in is safe", {
  for (s in t3_databases()$slug) expect_equal(t3_db_slug(s), s)
})

test_that("a database the registry does not know still works", {
  expect_equal(t3_db_slug("T3/Test"), "T3_Test")
  expect_equal(t3_db_slug("my.breedbase.example.org"), "my_breedbase_example_org")
  expect_equal(t3_db_name("T3/Test"), "T3/Test")       # returned unchanged
  expect_error(t3_db_slug("///"), "usable")
  expect_error(t3_db_slug(c("a", "b")), "single")
})

test_that("names are canonicalized, and an ambiguous host is not guessed at", {
  expect_equal(t3_db_name("barley.triticeaetoolbox.org"), "T3/Barley")
  expect_equal(t3_db_name("T3_WheatCAP"), "T3/WheatCAP")
  # Three USDA-GRIN databases share one host, so the host alone cannot say
  # which crop is meant: it resolves to nothing rather than to the first.
  expect_equal(t3_db_name("npgsweb.ars-grin.gov"), "npgsweb.ars-grin.gov")
  expect_equal(t3_db_slug("USDA-GRIN Oat"), "GRIN_Oat")
})

test_that("the registry has no duplicate names or slugs", {
  dbs <- t3_databases()
  expect_false(any(duplicated(dbs$name)))
  expect_false(any(duplicated(dbs$slug)))
  expect_true(all(nzchar(dbs$host)))
})

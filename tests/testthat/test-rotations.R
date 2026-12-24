test_that("partial Latin squares balance both sides of each pairing", {
  users = paste0("student", 1:10)
  for (seed in c(1, 23, 100)) {
    for (count in c(1, 2, 5, 9)) {
      roster = peer_roster_create(count, users, seed, write_csv = FALSE)
      pairs = peer_roster_expand("course", roster, suffix_review = "-review")
      expect_equal(nrow(pairs), 10 * count)
      expect_true(all(pairs$aut != pairs$rev))
      expect_false(anyDuplicated(pairs[c("aut", "rev")]) > 0)
      expect_true(all(table(pairs$rev, pairs$rev_no) == 1))
      expect_true(all(table(pairs$aut) == count))
    }
  }
})

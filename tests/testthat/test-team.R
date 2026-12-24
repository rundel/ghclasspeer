test_that("team assignments are reproducible, balanced and exclude team members", {
  users = paste0("s", 1:40)
  teams = rep(letters[1:10], each = 4)
  make = function() peer_roster_create_team(4, users, teams, seed = 42)
  roster = make()
  expect_identical(roster, make())
  file = withr::local_tempfile(fileext = ".csv")
  readr::write_csv(roster, file)
  rows = peer_roster_expand("course", file, suffix_review = "-review")
  expect_equal(nrow(rows), 40)
  expect_setequal(rows$rev, users)
  expect_true(all(teams[match(rows$rev, users)] != rows$aut))
  expect_true(all(table(rows$repo_aut) == 4))
  expect_true(all(lengths(lapply(split(teams[match(rows$rev, users)], rows$aut), unique)) == 4))
  expect_equal(rows$contact, users[match(rows$aut, teams)])
  all = peer_roster_create_team(36, users, teams, seed = 1)
  expect_equal(ncol(all), 39)
})

test_that("unequal teams, malformed rosters and infeasible allocations are handled", {
  make = function(n) peer_roster_create_team(n, letters[1:6], c("a","b","b","c","c","c"), seed = 1)
  expect_error(make(4), "Too few")
  roster = make(3)
  expect_setequal(unlist(roster[roster$user == "c", 4:6]), letters[1:3])
  roster$rev1[1] = roster$rev2[1]
  expect_error(peer_roster_process(roster), "distinct")
  roster$rev1[1] = "d"
  expect_error(peer_roster_process(roster), "other teams")
  roster$team_members[1] = "a"
  expect_error(peer_roster_process(roster), "unique")
})

test_that("team files go to individuals and feedback returns once per team", {
  withr::local_dir(withr::local_tempdir())
  roster = peer_roster_create_team(2, letters[1:4], c("red","red","blue","blue"), seed = 3)
  for (team in roster$user) {
    dir.create(file.path("in", team), recursive = TRUE)
    writeLines(team, file.path("in", team, "work.R"))
  }
  writeLines("---\nparams:\n  q1_score: 5\n---", "review.Rmd")
  writeLines("---\nparams:\n  accuracy: 3\n---", "rating.Rmd")
  sent = peer_stage("course", roster, "work.R", "in", "review",
                    local_path_review = "review.Rmd", preview = FALSE)
  expect_setequal(attr(sent, "publication")$recipient, letters[1:4])
  scores = peer_score_review("course", roster, "review.Rmd", local_root = "review", write_csv = FALSE)
  expect_true(all(scores$rev1_q1 == "5" & scores$rev2_q1 == "5"))
  ret = peer_stage("course", roster, "work.R", "review", "return", "return",
                   form_review = "review.Rmd", local_path_rating = "rating.Rmd", preview = FALSE)
  expect_setequal(attr(ret, "publication")$recipient, c("a", "c"))
  expect_equal(nrow(ret), 12)
  expect_true(file.exists("return/red/rev1/work.R"))
  expect_identical(readLines("return/red/rev1/work.R"), "red")
  collect = function(layout) peer_score_rating("course", roster, "rating.Rmd", layout = layout,
                                               local_root = "return", write_csv = FALSE)
  expect_error(collect("wide"), "long")
  expect_setequal(collect("long")$user, letters[1:4])
  local_mocked_bindings(
    repo_files = function(repo, ...) {
      tibble::tibble(path = c("work.R", "aut1/work.R", "aut2/work.R"), sha = "same")
    },
    github_api_repo_get_file = function(...) mock_contents("work"),
    issue_create = function(repo, assignees, ...) {
      expect_length(repo, 2)
      expect_setequal(unlist(assignees), c("a", "c"))
      list()
    },
    .package = "ghclass"
  )
  local_mocked_bindings(peer_repo_put_file = function(...) list(result = list(content = list(sha = "ok"))))
  peer_return("course", roster, "work.R")
})

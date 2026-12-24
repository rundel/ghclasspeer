#' Create reviewer feedback form
#'
#' `peer_form_create_review` creates blank feedback forms for reviewers based on the user-specified number of questions.
#'
#' @param n Numerical. Number of score fields to be included in the YAML of the .Rmd file.
#' @param title Character. Title of form, defaults to "Reviewer feedback form."
#' @param fname File name or path. Spaces in the file name become underscores.
#'   The extension is normalized to `.Rmd`. Directory names are preserved.
#' @param dir Optional existing output directory. When supplied, use a plain
#'   file name in `fname`. The default writes relative paths from the working directory.
#' @param output Character. Output parameter for `.Rmd` file, defaults to `github_document`.
#' @param write_rmd Logical. Whether the feedback form should be saved to a `.Rmd` file in the current working directory, defaults to `TRUE`.
#' @param overwrite Logical. Should existing file or files with same name be overwritten, defaults to `FALSE`.
#' @param double_blind Logical. If `double_blind = FALSE`, the YAML will contain an `author` field, defaults to `TRUE`.
#'
#' @param rubric Optional inclusive scoring limits. Use a single pair such as
#'   `c(0, 10)` or one named pair per field, such as
#'   `list(q1_score = c(0, 5), q2_score = c(0, 10))`. Pass the same rubric and the
#'   original template to [peer_score_review()] to validate submissions.
#'
#' @examples
#' \dontrun{
#' peer_form_create_review(5, "Reviewer feedback for HW2", "rfeedback_hw2_blank")
#' }
#'
#' @family peer review functions
#'
#' @export
#'
peer_form_create_review = function(n, title = "Reviewer feedback form", fname = "feedback_blank_review",
                                   output = "github_document", write_rmd = TRUE, overwrite = FALSE,
                                   double_blind = TRUE, dir = NULL, rubric = NULL) {
  ghclass::arg_is_pos_int_scalar(n)
  fields = paste0("q", seq_len(n), "_score")
  limits = if (is.null(rubric)) "[max. xxx points]" else peer_form_limits(fields, rubric)

  # YAML
  yaml_txt = sprintf(if (!double_blind) {
    "---\ntitle: %s\nauthor: [INSERT NAME]\noutput: %s\nparams:\n%s\n---\n\n\n"
  } else {
    "---\ntitle: %s\noutput: %s\nparams:\n%s\n---\n\n\n"
  },
  encodeString(title, quote = '"'),
  output,
  paste(paste0("  ", fields, ": [INSERT SCORE]"), collapse = "\n"))


  # Body
  resp = "Your response goes here..."
  body_txt = paste(
    "## Instructions",
    "Enter your feedback for each question below. Please replace `[INSERT SCORE]` in the `q*_score` fields in the YAML with the scores you give the author for each question.",
    "Please keep your review comments constructive and professional.",
    "## Feedback",
    paste(sprintf("#### %1$i. Place Question %1$i text here. %2$s\n\n%3$s",
                  seq_len(n), limits, resp), collapse = "\n\n"),
    sep = "\n\n"
  )

  # Ensure an empty line at the end of the file
  doc_txt = paste0(yaml_txt, body_txt, "\n")

  peer_form_output(doc_txt, fname, dir, write_rmd, overwrite)
}

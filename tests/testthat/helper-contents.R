mock_contents = function(bytes) {
  if (is.character(bytes)) bytes = charToRaw(bytes)
  list(size = length(bytes), encoding = "base64",
       content = paste(base64enc::base64encode(bytes), collapse = ""))
}

#' Re-encode a text file
#'
#' @param input The path of the text file.
#' @param from,to Respectively, the current and new encoding.
#' @param output The path and filename to write to. If `NULL`, the output is
#' written to the same path as `x`. If not `NULL`, `outputSuffix` is ignored.
#' @param outputSuffix The suffix to add to the filename. Only used if `output`
#' is `NULL`.
#' @param warn Passed on to [base::readLines()].
#' @param preventOverwriting Whether to prevent overwriting of existing files.
#' @param silent Whether to be silent or provide informative messages.
#'
#' @returns Invisibly, the contents of `x` (after conversion).
#' @rdname reEncodingTextfiles
#' @export
#'
#' @examples
re_encode_textfile <- function(input,
                               output = NULL,
                               from = "ISO-8859-1",
                               to = "UTF-8",
                               outputSuffix = "_reEnc",
                               warn = FALSE,
                               preventOverwriting = rock::opts$get("preventOverwriting"),
                               silent = rock::opts$get("silent")) {

  if (length(input) > 1) {
    stop(
      "For multiple textfiles, use `rock::re_encode_textfiles()`"
    );
  }

  msg(
    "\nStarting import of '", input, "' with '", from, "' encoding.\n",
    silent = silent
  );

  res <-
    readLines(
      input,
      encoding = from,
      warn = warn
    );

  msg(
    "\nSucceeded with import. Proceeding with conversion from '", from,
    "' encoding to '", to, "' encoding.\n",
    silent = silent
  );

  res <-
    iconv(
      res,
      from = from,
      to = to
    );

  if (is.null(output)) {
    outputName <- paste0(tools::file_path_sans_ext(input),
                         outputSuffix,
                         ".",
                         tools::file_ext(input));
  } else {
    outputName <- output;
  }

  msg(
    "\nSucceeded with import. Writing file to disk as '", outputName,
    "' with '", to, "' encoding.\n",
    silent = silent
  );

  writeTxtFile(
    x = res,
    output = outputName,
    encoding = to,
    preventOverwriting = preventOverwriting,
    silent = silent
  );

  msg(
    "\nSuccessfully saved converted file.\n",
    silent = silent
  );

  return(invisible(res));

}

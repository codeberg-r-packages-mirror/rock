#' Plot a code tree
#'
#' @param x The parsed source(s) object.
#' @param rootCode The root code for the tree (used to select 'subtrees').
#'
#' @returns A [DiagrammeR::render_graph()] object.
#' @export
#'
#' @examples
plot_tree <- function(x, rootCode = "codes") {

  if (!(inherits(x, "rock_parsedSources") |
        inherits(x, "rock_parsedSource"))) {
    stop("As `x`, you must pass either an `rock_parsedSource` or ",
         "an `rock_parsedSources` object (i.e. either the result ",
         "from a call to `rock::parseSource()` or the result from ",
         "a call to `rock::parseSources()`). However, you ",
         "provided an object of class ", vecTxtQ(x), ".");
  }

  fullTree <- x$fullyMergedCodeTrees;

  selectedTree <- data.tree::FindNode(fullTree, rootCode);

  graph <-
    data.tree::ToDiagrammeRGraph(
      selectedTree
    );

  graph <-
    do.call(
      rock::apply_graph_theme,
      c(list(graph = graph),
        rock::opts$get("theme_codeTreeDiagram"))
    );

  return(DiagrammeR::render_graph(graph));

}


#' Visualize a targets pipeline as an interactive network
#'
#' Creates an interactive visNetwork visualization of a targets pipeline,
#' with configurable node styling based on pattern matching.
#'
#' @param style_rules A list of styling rules. Each rule should have:
#'   \itemize{
#'     \item \code{pattern}: A regex pattern to match against node names
#'     \item \code{color}: Background color for matching nodes (default: "#1f77b4")
#'     \item \code{border}: Border color (default: "#333333")
#'     \item \code{shape}: Node shape - "ellipse", "box", "diamond", "triangle",
#'           "hexagon", etc. (default: "ellipse")
#'     \item \code{size}: Node size (default: 25)
#'     \item \code{borderWidth}: Border width (default: 1)
#'   }
#'   Rules are applied in order; later rules override earlier ones.
#' @param layout_direction Direction for hierarchical layout: "LR" (left-right),
#'   "RL", "UD" (up-down), or "DU" (default: "LR")
#' @param height Height of the visualization (default: "800px")
#' @param open_in_browser If TRUE, opens the visualization in the default
#'   browser. If FALSE, returns the visNetwork object (default: TRUE)
#'
#' @return If \code{open_in_browser = FALSE}, returns a visNetwork object.
#'   Otherwise, opens the visualization in a browser and returns invisibly.
#'
#' @examples
#' \dontrun
#' # Basic usage with defaults
#' tar_visnetwork_v2()
#'
#' # Custom styling rules
#' my_styles <- list(
#'   list(pattern = "^data_", color = "#9467bd", shape = "triangle"),
#'   list(pattern = "_model$", color = "#2ca02c", shape = "box"),
#'   list(pattern = "_plot$", color = "#e377c2", shape = "diamond")
#' )
#' tar_visnetwork_v2(style_rules = my_styles)
#'
#' # Return the widget instead of opening in browser
#' net <- tar_visnetwork_v2(open_in_browser = FALSE)
#' }
#'
#' @export
tar_visnetwork_v2 <- function(
    style_rules = NULL,
    layout_direction = "LR",
    height = "800px",
    open_in_browser = TRUE
) {
  if (!requireNamespace("targets", quietly = TRUE)) {
    stop("Package 'targets' is required. Install it with: install.packages('targets')")
  }
  if (!requireNamespace("visNetwork", quietly = TRUE)) {
    stop("Package 'visNetwork' is required. Install it with: install.packages('visNetwork')")
  }

  net <- targets::tar_network()


  nodes <- net$vertices
  nodes$id <- nodes$name
  nodes$label <- nodes$name


  nodes$color.background <- "#1f77b4"
  nodes$color.border <- "#333333"
  nodes$color.highlight.border <- "#333333"
  nodes$shape <- "ellipse"
  nodes$size <- 25
  nodes$borderWidth <- 1

  if (!is.null(style_rules)) {
    for (rule in style_rules) {
      if (is.null(rule$pattern)) next
      matches <- grepl(rule$pattern, nodes$name)
      if (any(matches)) {
        if (!is.null(rule$color)) nodes$color.background[matches] <- rule$color
        if (!is.null(rule$border)) nodes$color.border[matches] <- rule$border
        if (!is.null(rule$highlight_border)) nodes$color.highlight.border[matches] <- rule$highlight_border
        if (!is.null(rule$shape)) nodes$shape[matches] <- rule$shape
        if (!is.null(rule$size)) nodes$size[matches] <- rule$size
        if (!is.null(rule$borderWidth)) nodes$borderWidth[matches] <- rule$borderWidth
      }
    }
  }

  net_plot <- visNetwork::visNetwork(
    nodes = nodes,
    edges = net$edges,
    width = "100%",
    height = height
  ) |>
    visNetwork::visHierarchicalLayout(
      direction = layout_direction,
      sortMethod = "directed"
    ) |>
    visNetwork::visOptions(
      highlightNearest = TRUE,
      nodesIdSelection = TRUE
    )

  if (open_in_browser) {
    tmpfile <- tempfile(fileext = ".html")
    htmlwidgets::saveWidget(net_plot, file = tmpfile, selfcontained = TRUE)
    utils::browseURL(tmpfile)
    invisible(net_plot)
  } else {
    net_plot
  }
}
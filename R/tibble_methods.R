#' @name as_tibble
#' @rdname as_tibble
#' @inherit tibble::as_tibble
#' @return `tibble`
#' 
#' @importFrom SpatialExperiment spatialCoords
#' @importFrom purrr reduce
#' @importFrom purrr map
#' @importFrom tidyr spread
#' @importFrom tibble enframe
#' @importFrom SummarizedExperiment colData
#' @importFrom pkgconfig get_config
#' 
#' @examples
#' example(read10xVisium)
#' spe |>
#'     as_tibble()
#' @export
as_tibble.SpatialExperiment <- function(x, ...,
    .name_repair = c("check_unique", "unique", "universal", "minimal"),
    rownames = pkgconfig::get_config("tibble::rownames", NULL)) {
    
    # Extract cell metadata
    x_col_data <- 
        x |>
        colData()
    
    # Add cell label column to cell metadata from SpatialExperiment column names
    x_col_data[c_(x)$name] <- 
        colnames(x)
    
    # Convert to tibble
    x_col_data |> 
        tibble::as_tibble() |>
        dplyr::relocate(c_(x)$name) |>
        
        # Add spatial coordinate information to cell metadata
        left_join(
            x |> 
                SpatialExperiment::spatialCoords() |> 
                tibble::as_tibble(rownames = c_(x)$name), 
            by = c_(x)$name, 
            multiple = "first"
        ) |>
  
        # Attach reduced dimensions, only if I have reduced dimensions and special datasets
        (\(.x) {
            if (ncol(x@int_colData@listData$reducedDims) > 0)
                cbind(.x, special_datasets_to_tibble(x, ...))
            else
                .x
        })()
}

#' @name glimpse
#' @rdname glimpse
#' @inherit pillar::glimpse
#'
#' @examples
#' example(read10xVisium)
#' spe |>
#'     glimpse()
NULL

#' @title Annotate a Seurat object from ImmunData (by barcode)
#'
#' @description
#' Copy selected columns from `idata` to Seurat metadata using
#' the cell barcode. This is the simplest way to transfer data from `immundata`
#' to Seurat object, e.g., for plotting data on UMAP.
#'
#' @param idata An [immundata::ImmunData] object.
#' @param sdata A Seurat object (cells are columns; barcodes are `colnames(sdata)`).
#' @param cols Character vector with names of columns in `idata` to copy.
#'   Typical choices: `"clonal_prop_bin"` or `"clonal_rank_bin"`.
#'
#' @return The updated Seurat object with new metadata columns.
#'
#' @seealso
#' [ImmunData], [SeuratObject::AddMetaData]
#'
#' @details
#' See functions `annotate_clonality_rank` and `annotate_clonality_prop` in `immunarch` package.
#'
#'
#' @examples
#' \dontrun{
#' # After annotating receptors:
#' idata <- annotate_clonality_prop(idata)
#'
#' # Transfer the clonality bin to Seurat.
#' sdata <- annotate_seurat(idata, sdata, cols = "clonal_prop_bin")
#' # If you have Seurat and a UMAP reduction, you can plot the clonality bin.
#' # Seurat::DimPlot(sdata, reduction = "umap", group.by = "clonal_prop_bin", shuffle = TRUE)
#'
#' # Alternative: rank bins
#' idata <- annotate_clonality_rank(idata, bins = c(10, 100))
#' sdata <- annotate_seurat(idata, sdata, cols = "clonal_rank_bin")
#' }
#'
#' @concept Annotation
#' @export
annotate_seurat <- function(idata,
                            sdata,
                            cols) {
  checkmate::assert_r6(idata, "ImmunData")
  checkmate::assert_class(sdata, classes = "Seurat")
  checkmate::assert_character(cols, min.len = 1, any.missing = FALSE)

  ann <- idata$annotations
  bcsym <- immundata::imd_schema_sym("barcode")
  bcname <- immundata::imd_schema("barcode")

  missing_cols <- setdiff(c(bcname, cols), colnames(ann))
  if (length(missing_cols) > 0) {
    cli::cli_abort(
      "ImmunData is missing {.field {missing_cols}}. Use {.code colnames(idata)} to list the available columns."
    )
  }

  # TODO: mind that we use distinct() here - there could be edge cases
  df <- ann |>
    dplyr::select(barcode = !!bcsym, dplyr::all_of(cols)) |>
    dplyr::distinct(!!rlang::sym("barcode"), .keep_all = TRUE) |>
    collect()

  meta <- as.data.frame(df[, cols, drop = FALSE])
  rownames(meta) <- df$barcode

  SeuratObject::AddMetaData(sdata, metadata = meta)
}

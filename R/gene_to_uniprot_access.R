#' Retrieve UniProtKB accession IDs from gene symbols using UniProt REST API
#'
#' This function queries the UniProt REST API (\url{https://rest.uniprot.org/})
#' to convert a list of gene symbols into their corresponding UniProtKB
#' accession IDs. It automatically splits large gene lists into smaller
#' batches to avoid API URL length limitations and supports recursive querying.
#'
#' @param genes A character vector of gene symbols (e.g., \code{c("TP53", "BRCA1", "EGFR")}).
#' @param batch_size Integer. \[ Invalid parameter. \] Maximum number of genes to query per batch.
#' Default is \code{100}. If the total number of genes exceeds this value,
#' the function recursively splits the input into smaller groups.
#' @param organism_id Integer. NCBI taxonomy ID for the organism.
#' Default is \code{9606} (Homo sapiens).
#' @param return_all Logical. If \code{TRUE}, return all matched entries for each gene.
#' If \code{FALSE} (default), only one unique entry per gene will be kept.
#'
#' @return A tibble (data frame) containing at least two columns:
#' \describe{
#'   \item{Gene_Name}{Gene symbol(s) returned by UniProt.}
#'   \item{Entry}{UniProtKB accession ID(s).}
#' }
#' If a gene has no UniProt entry, it will appear with \code{NA} in the \code{Entry} column.
#'
#' @details
#' The function uses the \code{uniprotkb/search} endpoint of the UniProt REST API.
#' When the number of genes exceeds the specified \code{batch_size}, it recursively
#' splits them into smaller batches. This helps avoid issues with long query URLs
#' or API truncation when using multiple OR-connected terms.
#'
#' The query uses the field \code{gene_exact:} to ensure accurate matches
#' for each gene name.
#'
#' @examples
#' \dontrun{
#' # Example: Query several human genes
#' genes <- c("TP53", "EGFR", "BRCA1", "KRAS", "BRAF", "PIK3CA", "NDC80")
#' res_list <- lapply(genes, function(gene){
#' get_gene_to_uniprot_access(genes = gene) %>% dplyr::filter(Gene_Name == gene)
#' })
#' df <- dplyr::bind_rows(res_list)
#' print(df)
#' 
#' # Example: Return all matches (including synonyms)
#' res_list_all <- lapply(genes, function(gene){
#' get_gene_to_uniprot_access(genes = gene, 
#'                             organism_id = 9606, 
#'                             return_all = TRUE) %>% 
#'                             dplyr::filter(Gene_Name == gene)
#' })
#' df_all <- dplyr::bind_rows(res_list_all)
#' print(df_all)
#' 
#' }
#'
#' @importFrom httr GET stop_for_status content
#' @importFrom readr read_tsv
#' @importFrom dplyr rename distinct bind_rows
#' @export

get_gene_to_uniprot_access <- function(genes, batch_size = 100 ,organism_id = 9606, return_all = FALSE) {
  
  # --- 基础递归逻辑 ---
  if (length(genes) > batch_size) {
    message(paste0("基因数量超过",batch_size,"，分批查询..."))
    # 每次取25个，递归处理
    res_list <- lapply(
      split(genes, ceiling(seq_along(genes) / batch_size)),
      function(batch) get_gene_to_uniprot_access(batch, organism_id, return_all)
    )
    return(dplyr::bind_rows(res_list))
  }
  
  # --- 单批次处理（<=100个基因） ---
  query <- paste(paste0("gene_exact:", genes), collapse = " OR ")
  url <- paste0(
    "https://rest.uniprot.org/uniprotkb/search?",
    "query=(", URLencode(query), ")+AND+organism_id:", organism_id,
    "&fields=accession,gene_primary",
    "&format=tsv"
  )
  # print(url)
  res <- httr::GET(url)
  httr::stop_for_status(res)
  
  df <- readr::read_tsv(httr::content(res, as = "text", encoding = "UTF-8"), show_col_types = FALSE)
  
  # 某些结果可能没有“Gene Names (primary)”列（空返回时）
  if (!"Gene Names (primary)" %in% colnames(df)) {
    return(data.frame(Gene_Name = genes, Entry = NA))
  }
  
  df <- df %>%
    dplyr::rename(Gene_Name = `Gene Names (primary)`)
  
  if (!return_all) {
    df <- dplyr::distinct(df, Gene_Name, .keep_all = TRUE)
  }
  
  return(df)
}

#' Retrieve UniProtKB accession IDs from gene symbols (parallel version)
#'
#' This function is a parallelized version of `get_gene_to_uniprot_access()`.
#' It uses the `furrr` package to query the UniProt REST API for batches of genes,
#' speeding up retrieval for large gene lists.
#'
#' @param genes A character vector of gene symbols.
#' @param organism_id NCBI taxonomy ID for the organism. Default 9606 (Homo sapiens).
#' @param return_all Logical. If TRUE, return all matched entries per gene.
#'
#' @return A tibble with columns:
#' \describe{
#'   \item{Gene_Name}{Gene symbol(s) returned by UniProt.}
#'   \item{Entry}{UniProtKB accession ID(s).}
#' }
#'
#' @examples
#' \dontrun{
#' library(furrr)
#' ## Explicitly specifying number of workers
#' ## (default is parallelly::availableCores())
#' plan(multisession, workers = 4)
#' message("Number of parallel workers: ", nbrOfWorkers())
#' genes <- c("TP53", "BRCA1", "EGFR", "KRAS", "BRAF", "PIK3CA")
#' df <- get_gene_to_uniprot_access2(genes)
#' }
#' ## Explicitly close multisession workers by switching plan
#' plan(sequential)
#' 
#' @importFrom httr GET stop_for_status content
#' @importFrom readr read_tsv
#' @importFrom dplyr rename distinct bind_rows
#' @importFrom furrr future_map
#' @export
get_gene_to_uniprot_access2 <- function(genes, organism_id = 9606, return_all = FALSE) {
  if (!requireNamespace("furrr", quietly = TRUE)) stop("Package 'furrr' is required for parallel execution.")
  
  batch_size = 1
  # 分批处理
  gene_batches <- split(genes, ceiling(seq_along(genes)/batch_size))
  
  # 并行处理每个批次
  res_list <- furrr::future_map(gene_batches, function(batch) {
    query <- paste(paste0("gene_exact:", batch), collapse = " OR ")
    url <- paste0(
      "https://rest.uniprot.org/uniprotkb/search?",
      "query=(", URLencode(query), ")+AND+organism_id:", organism_id,
      "&fields=accession,gene_primary",
      "&format=tsv"
    )
    res <- httr::GET(url)
    httr::stop_for_status(res)
    
    df <- readr::read_tsv(httr::content(res, as = "text", encoding = "UTF-8"), show_col_types = FALSE)
    
    if (!"Gene Names (primary)" %in% colnames(df)) {
      df <- data.frame(Gene_Name = batch, Entry = NA)
    } else {
      df <- df %>%
        dplyr::rename(Gene_Name = `Gene Names (primary)`)
      if (!return_all) df <- dplyr::distinct(df, Gene_Name, .keep_all = TRUE)
    }
    df
  })
  
  # 合并所有批次结果
  dplyr::bind_rows(res_list)
}






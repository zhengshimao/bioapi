#' Submit peptide sequence to VaxiJen v2.0 for antigenicity prediction
#'
#' This function sends a peptide/protein sequence to the VaxiJen 2.0 web server
#' and retrieves the prediction result. VaxiJen is an alignment-independent
#' method for antigen prediction based on auto-cross covariance (ACC)
#' transformation of protein sequences.
#'
#' @param seq Character string. Amino acid sequence to be analyzed.
#' @param target Character string, one of \code{"tumour"}, \code{"bacteria"},
#'   \code{"virus"}, \code{"parasite"}, or \code{"fungal"}.
#'   Defines the target organism type for prediction.
#' @param threshold Numeric (default = 0.4). Threshold value for antigenicity
#'   classification.
#' @param score_only Logical (default = \code{TRUE}). If \code{TRUE}, returns
#'   only the antigenicity score; if \code{FALSE}, returns a tibble with detailed
#'   results including sequence, target, threshold, score, and prediction label.
#'
#' @return If \code{score_only = TRUE}, returns a numeric value of the
#'   antigenicity score.
#'   If \code{score_only = FALSE}, returns a tibble with the following columns:
#'   \itemize{
#'     \item \code{seq}: input sequence
#'     \item \code{target}: prediction target organism
#'     \item \code{threshold}: threshold used
#'     \item \code{score}: predicted antigenicity score
#'     \item \code{prediction}: classification ("Probable ANTIGEN" or "Probable NON-ANTIGEN")
#'   }
#'
#' @examples
#' seq <- "KETTSDDVSAANTNSLKKSTRVTKNKLRNT"
#' get_post_VaxiJen(seq, target = "tumour", threshold = 0.4, score_only = TRUE)
#' get_post_VaxiJen(seq, target = "tumour", threshold = 0.4, score_only = FALSE)
#'
#' @seealso \url{https://ddg-pharmfac.net/vaxijen/}
#'
#' @export
get_post_VaxiJen <- function(seq,
                        target = c("tumour", "bacteria","virus", "parasite", "fungal"),
                        threshold = 0.4,
                        score_only = TRUE
                        ){
  # 检查参数
  stopifnot(!missing(seq))

  uploaded_file <- ""
  target <- match.arg(target, choices = target)
  stopifnot(target %in%  c("tumour", "bacteria","virus", "parasite", "fungal"))

  threshold <- as.character(threshold)
  message("target:",target)
  message("threshold:",threshold)


  submit_url <- "https://ddg-pharmfac.net/vaxijen/scripts/VaxiJen_scripts/VaxiJen3.pl"
  # 构造表单请求
  res <- httr::POST(
    url = submit_url,
    body = list(
      seq = seq,
      uploaded_file = uploaded_file,  # 不上传文件
      Target = target, # target organism     # 也可以 "bacteria" "virus" "tumour" "parasite" "fungal" 等
      Verbose = "A",              # 打开详细模式
      SequenceOnOff = "A",        # 必须勾选，否则不分析
      SummaryMode = "A",          # 输出 summary
      threshold = threshold,      # 阈值
      submit = "Submit"
    ),
    encode = "form"
  )
  doc <- rvest::read_html(httr::content(res, "text"))
  doc <- rvest::html_text(doc)
  # cat(doc)

  # 解析结果页面

  # 提取预测结果（示例：取“Probable ANTIGEN” 或得分)
  
  prediction <- stringr::str_extract(doc, "Probable ANTIGEN|Probable NON-ANTIGEN")
  score <- stringr::str_extract(doc, "Overall Protective Antigen Prediction = \\d+\\.\\d+") %>%
    stringr::str_remove("Overall Protective Antigen Prediction = ")
  message("prediction:",prediction)
  message("score:",score)
  if(score_only){
    return(as.numeric(score))
  }else{
    return(
      tibble::tibble(seq = seq,
             target = target,
             threshold = as.numeric(threshold),
             score = as.numeric(score),
             prediction = prediction
      )
    )
  }
}




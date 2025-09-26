usethis::create_package("G:/my_github/bioapi/")
# 协议

usethis::use_mit_license()
# 修改DESCRIPTION

# 添加管道符
usethis::use_pipe(export = TRUE)
devtools::document() # 将其导入到命名空间

# 添加R包
# usethis::use_package("TCGAbiolinks",min_version = "2.24.3")
# usethis::use_package("xml2")
# usethis::use_package("dplyr")
# usethis::use_package("readr")

# usethis::use_package("tidyselect")

# usethis::use_package("tibble")

usethis::use_package("rvest")
usethis::use_package("httr")
usethis::use_package("stringr")
usethis::use_package("tibble")

# 写R函数

# 添加函数注释
devtools::document()

devtools::clean_dll() # 清除包中的 动态链接库（DLL）文件，这些文件是在包包含 C/C++/Fortran 代码时由 R CMD build 或 R CMD INSTALL 编译生成的。
devtools::clean_vignettes() # 清除包中构建过程中生成的 vignette 临时文件和中间产物。


# 检查
devtools::check(vignettes = FALSE) # 不检查bignettes

# build R包 # "G:/my_github/TCGAeasy_0.0.0.9000.tar.gz"
devtools::build()

# # vignette
# # usethis::use_vignette("TCGAeasy.qmd", "Easy Access and Analysis Tools for TCGA Data")
# usethis::use_vignette("TCGA_download.qmd", "Download TCGA Data.")
# # usethis::use_vignette("TCGA_download2.qmd", "Download TCGA Data.")
# usethis::use_vignette("Read_TCGA_XML.qmd",  "Read TCGA Clinical XML files Quickly.")
# usethis::use_vignette("Read_TCGA_XML2.qmd", "Read TCGA Clinical XML files Simply.")
# # 分析整理临床信息
# usethis::use_vignette("Read_TCGA_XML3.qmd", "Analysis of TCGA Clinical.")
# 
# usethis::use_vignette("TCGA_Cox.qmd", "Cox Proportional Hazards Model.")
# ##  构建 vignette
# devtools::build_vignettes()
# ### 单个构建
# quarto::quarto_render("vignettes/TCGA_download.qmd")
# # rmarkdown::render("vignettes/TCGA_download.Rmd") # RMD

# 安装本地包
install.packages("./",repos = NULL, type = "source")

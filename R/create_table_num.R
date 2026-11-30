#' Create table with numeric measures summary
#'
#' @param df Data frame containing numeric variables and grouping variable.
#' @param dev Name of the column to group by (must be a factor or character).
#' @param transl Vector of strings corresponding to the columns in `df` (excluding `dev`).
#' @param normuse Boolean, for using normality test (`shapiro.test`). If FALSE, uses median/IQR always.
#' @return A data frame with numeric measures (mean/median +/- sd/[range]), group labels and p-value.
#'         Note: Column names of the output are set to Russian ("Параметр", levels of `dev`, "p-уровень") based on current logic.
#' @export
#' @import dplyr
#' @examples
#' # df <- dplyr::tibble(
#' #   a = factor(c("D", "F", "F", "D"), levels = c("D", "F")),
#' #   b = c(1:4),
#' #   c = c(5:8)
#' # )
#'
#' # dev <- "a"
#' # transl <- c("group", "gender", "head color")
#' # create_table_num(df, dev, transl)
#' # Helper function two_level_num for 2 levels (t-test or Wilcoxon)
#' # Helper function three_level_num for 3 levels (ANOVA or Kruskal-Wallis)
#' # Helper function one_level_num for 1 level (Single group summary only)


create_table_num <- function(df, dev, transl, normuse = TRUE){
    if (length(levels(df[[dev]])) == 2){
      two_level_num(df, dev, transl, normuse)
    }else if (length(levels(df[[dev]])) == 3){
      three_level_num(df, dev, transl, normuse)
      }else if (length(levels(df[[dev]])) == 1){
        one_level_num(df, dev, transl, normuse)
  }else{
        print(paste('Уровней:',length(levels(df[[dev]]))))
  }
}
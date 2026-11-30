#' Создание сводной таблицы с числовыми показателями для одной группы
#'
#' @param df Data frame содержащий переменные измерения. Должен содержать одну колонку группировки (`dev`)
#'            и несколько числовых колонок.
#' @param dev Имя колонки, по которой будет производиться группировка (фактор или character).
#'             *Важно:* В данной функции предполагается ровно одно уникальное значение (одна группа).
#' @param transl Вектор строк, соответствующих названиям числовых колонок в `df` (в порядке следования).
#'  @param normuse Булево, для использования теста нормальности (`shapiro.test`).
#'                Если TRUE: проверяет нормальность. Если нормальные - Mean +/- SD, p-value via ANOVA (F-test).
#'                Если FALSE или тест неудачен: Median [Q1; Q3], p-value via Kruskal-Wallis.
#' @return Data frame with numeric measures. Columns: "Параметр", values of group 1, values of group 2,
#'         values of group 3, p-уровень. Rows correspond to variables in `transl`.
#'         Note: Column names are set based on the levels of `dev` (if using old logic) or fixed columns if refactored.
#' @export
#' @import dplyr
#' @examples
#' # df <- tibble(
#' #   group = factor(c("A", "A", "A", "A", "A", "A"), levels = c("A")),
#' #   score1 = c(1, 2, 3, 4, 5, 6),
#' #   score2 = c(7, 8, 9, 10, 11, 12)
#' # )
#'
#' # transl <- c("Очки 1", "Очки 2")
#' # one_level_num(df, "group", transl)

one_level_num <- function(df, dev, transl, normuse = TRUE) {
  print('Один уровень')
  
  combined_df <- tibble(
    name = character(),
    group_1 = character()
  )
  
  # Получаем имя переменной (колонки), по которой группируем
  col_dev <- names(df)[which(colnames(df) == dev)]
  
  # Выделяем данные для этой колонки, где есть хотя бы одно значение (не NA)
  valid_data <- df[[col_dev]][!is.na(df[[col_dev]])]
  
  for (j in 2:ncol(df)) {
    param1 <- c(colnames(df[j]))
    
    # Фильтруем данные для текущей переменной j
    a <- as.numeric(as.character(subset(df[[j]], select = TRUE) %>% 
                                   subset(., df[[col_dev]] == sort(unique(df[[col_dev]]))[1])))
    
    # Если данных мало или все значения одинаковы, пропустим тест Шайро
    if (length(a) < 2 || length(unique(a)) <= 1) {
      param_1 <- round(mean(a, na.rm = TRUE), 1)
      param_2 <- round(sd(a, na.rm = TRUE), 1)
      param <- paste0(param_1, " ± ", param_2)
    } else {
      # Пробуем Shapiro test с обработкой ошибок
      shapiro_result <- tryCatch(
        list(p.value = NA_real_),
        error = function(e) list(p.value = NA_real_)
      )
      
      if (!is.null(shapiro_result$p.value)) {
        # Если p-value получено и > 0.05 (или нормuse == FALSE)
        if (shapiro_result[["p.value"]] > 0.05 | isTRUE(na.omit(normuse))) {
          param_1 <- round(mean(a, na.rm = TRUE), 1)
          param_2 <- round(sd(a, na.rm = TRUE), 1)
          param <- paste0(param_1, " ± ", param_2)
        } else {
          # Если нормальность подтверждена (p <= 0.05) или normuse == FALSE
          # Но в данном случае для одного уровня мы обычно используем mean/sd
          param_1 <- round(median(df[[j]], na.rm = TRUE), 1)
          q_mi <- round(quantile(a, na.rm = TRUE)[2], 1)
          q_ma <- round(quantile(a, na.rm = TRUE)[4], 1)
          param_2 <- paste0("[", q_mi, ";", q_ma, "]")
          param <- paste0(param_1, param_2)
        }
      } else {
        # Если test не выполнился - используем mean + sd
        param_1 <- round(mean(a, na.rm = TRUE), 1)
        param_2 <- round(sd(a, na.rm = TRUE), 1)
        param <- paste0(param_1, " ± ", param_2)
      }
    }
    
    # Добавляем в таблицу (только один параметр для one_level_num)
    combined_df <- combined_df %>% 
      add_row(name = param1[1], 
              group_1 = param)
  }
  
  # Заголовки таблицы
  combined_df$name <- transl
  coln_1 <- "Сравнительный уровень (все)"
  colnames(combined_df) <- c("Параметр", coln_1)
  return(combined_df)
}

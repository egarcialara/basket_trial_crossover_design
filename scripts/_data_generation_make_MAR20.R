"
Read existing file (full case) 
save dataframe with MAR

-------------------------------------
INPUT
-- dataframe (full case)
-- dropout: the percentage of patients who will dropout

OUTPUT
-- dataframe (MAR)
"



func.make.MAR <- function(df_, dropout=0.2){
  # set.seed(123)
  
  N_VISITS_PER_PERIOD = length(unique(df_$Visit_type))
  N.SUBJ.DROP <- round(DROPOUT * n_distinct(df_$subj_id))
  
  # --------------------------------
  # Dropout visit: the visit where the missing-ness is based on. it is random, but always in the second period
  # Apply dropout: on visits STRICTLY AFTER the dropout visit
  
  df.dropout <- df_ %>%
    mutate(
      visit.numeric = as.numeric(as.factor(Visit_type)) + N_VISITS_PER_PERIOD*as.numeric(as.character(Period))
    ) %>%
    # filter(visit.numeric > (N_VISITS_PER_PERIOD + 1)) %>%        # no dropout in first period or before first visit of second
    dplyr::group_by(subj_id) %>%
    dplyr::mutate(
      dropout.visit = sample((N_VISITS_PER_PERIOD+1):(max(visit.numeric)-1), size=n_distinct(subj_id), replace=TRUE)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::reframe(
      dropout.subj.score = max(Y),
      .by=c(subj_id, dropout.visit),
    ) %>%
    mutate(
      weight = plogis(0 + 1 * scale(dropout.subj.score)[,1]) # scale for normalising, [,1] for getting norm. values
    ) 
  
  # Sample patients, weighted by severity
  drop_ids <- sample(df.dropout$subj_id, size = N.SUBJ.DROP, prob = df.dropout$weight, replace = FALSE)
  
  # Apply dropout
  df_ <- df_ %>%
    left_join(df.dropout, by = "subj_id") %>%
    mutate(
      visit.numeric = as.numeric(as.factor(Visit_type)) + N_VISITS_PER_PERIOD*as.numeric(as.character(Period))
    ) %>%
    mutate(
      Y = if_else(subj_id %in% drop_ids & visit.numeric > dropout.visit,
                  NA_real_, Y
      )
    ) %>%
    select(-c(dropout.visit, visit.numeric, dropout.subj.score, weight))
  
  return(df_)
}

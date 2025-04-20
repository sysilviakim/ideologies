##Missing Value
# symbolic independents
map_int(ces_final, ~ .x %>%
          filter(is.na(symbolic)) %>%
          nrow()
)

# policy perference answers
map_int(ces_final, ~ .x %>%
          filter(is.na(operational_score)) %>%
          nrow()
)

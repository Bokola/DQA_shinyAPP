#  save as excel workbook
check_out <- check_out |>
  filter(!enrl_pid %in% locked_pids$pid) |>
  filter(!variable %in% c("enrl_bs_result_cl"))
check_out_1 <- check_out %>%
  group_by(enrl_pid) %>%
  dplyr::mutate(id = cur_group_id()) %>%
  ungroup() %>%
  # leave biodata vars out
  dplyr::select(-enrl_pid)
check_out_1 <- check_out_1 |>
  dplyr::select(id, dplyr::everything())

readr::write_csv(check_out_1, file.path(report.location, "checked.csv"))
events <- unique(check_out$event)
# for (i in seq_along(events)){
#   message('writing sheet ', events[[i]])
#   write.xlsx(
#     x = as.data.frame(subset(check_out_1, event == events[[i]])),
#     file = file.path(report.location,
#                      paste0('Misssingness_checks_',
#                             format(Sys.Date(), "%B %d, %Y"), '.xlsx')),
#     sheetName = events[[i]],
#     append = T,
#     row.names = F
#   )
# }

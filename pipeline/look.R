# Temporary: look at how each source holds its totals
suppressPackageStartupMessages({library(readr); library(dplyr); library(janitor); library(jsonlite); library(phsmethods)})
options(width = 200, pillar.width = 200, tibble.print_max = 200, tibble.print_min = 60)
get <- function(id) { u <- fromJSON(paste0("https://www.opendata.nhs.scot/api/3/action/resource_show?id=", id))$result$url; read_csv(u, show_col_types = FALSE, guess_max = 1e6) %>% clean_names() }
h <- function(x) cat("\n\n#####", x, "\n")
look <- get("6f2e3da0-b1b5-46cc-ac04-78495daedfa3")
h("specialty lookup"); print(names(look)); print(nrow(look)); print(look %>% count(specialty) %>% filter(n > 1)); print(look %>% filter(grepl("Z9|^All|General Surg|excl", paste(specialty, specialty_name))))
planned <- function(id, name, datecol, vals) {
  d <- get(id); if (any(grepl("week_wait$", names(d)))) d$number_waiting <- rowSums(d[grepl("week_wait$", names(d))], na.rm = TRUE); h(name); print(names(d)); d$dt <- d[[datecol]]; latest <- sort(unique(d$dt), decreasing = TRUE); print(head(latest, 3)); if ("patient_type" %in% names(d)) print(d %>% count(patient_type))
  j <- d %>% left_join(look %>% distinct(specialty, .keep_all = TRUE) %>% select(specialty, specialty_name), by = "specialty")
  for (t in intersect(c(latest[1], 20250930), latest)) { cat("\n--", t, "\n"); x <- j %>% filter(dt == t, hbt == "S92000003")
    print(x %>% mutate(kind = case_when(is.na(specialty_name) ~ paste("NOT IN LOOKUP:", specialty), grepl("^Z9|^All", specialty) | grepl("^All", specialty_name) ~ paste("ALL ROW:", specialty, specialty_name), grepl("excl Vasc|General Surgery|Vascular", specialty_name) ~ paste(specialty, specialty_name), TRUE ~ "other named")) %>% group_by(patient_type = if ("patient_type" %in% names(x)) patient_type else "-", kind) %>% summarise(rows = n(), across(all_of(vals), ~ sum(.x, na.rm = TRUE)), .groups = "drop")) }
  invisible(j)
}
j <- planned("093f04a5-bb8f-4ce6-9016-d4fa0a912630", "ongoing waits", "month_end", "number_waiting")
h("ongoing: unmatched codes ever"); print(j %>% filter(is.na(specialty_name)) %>% group_by(specialty) %>% summarise(from = min(dt), to = max(dt), n = n()))
planned("10dd6ca4-1868-464c-8d20-7f9261070484", "additions and removals", "quarter_ending", c("additions", "removals"))
planned("4c091d26-1492-41e5-9577-832cbc1cd4cf", "completed waits", "quarter_ending", c("number_seen", "waited_over12weeks"))
d <- get("10dfe6f3-32de-4039-84c2-7e7794a06b31"); h("diagnostics"); print(names(d)); print(max(d$month_ending)); print(d %>% count(hbt)); m <- max(d$month_ending); print(d %>% filter(month_ending == m) %>% group_by(scot = hbt == "S92000003", diagnostic_test_type, diagnostic_test_description) %>% summarise(n = sum(number_on_list, na.rm = TRUE), .groups = "drop")); print(d %>% count(waiting_time))
a <- get("a5f7ca94-c810-41b5-a7c9-25c18d43e5a4"); h("A&E weekly"); print(names(a)); print(max(a$week_ending_date)); print(a %>% count(attendance_category)); print(a %>% count(department_type))

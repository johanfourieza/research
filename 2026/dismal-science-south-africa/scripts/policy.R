# S43 uses the earlier twelve-topic classification. Each speech gets one
# vote, so a speech with twice as many paragraphs has no extra influence.
paras <- read_csv("data/policy.csv.gz", show_col_types = FALSE)
speeches <- paras |>
  mutate(address = sub("#p[0-9]+$", "", paragraph_id)) |>
  summarise(across(firms:other, mean), n = n(), .by = c(address, source))
stopifnot(
  nrow(paras) == 7496, nrow(speeches) == 65,
  sum(speeches$source == "sona") == 33, sum(speeches$n[speeches$source == "sona"]) == 5141
)
long <- pivot_longer(speeches, firms:other, names_to = "topic")
results <- long |>
  summarise(
    all = mean(value), sona = mean(value[source == "sona"]),
    budget = mean(value[source == "budget"]), .by = topic
  ) |>
  left_join(read_csv("data/policy_research.csv", show_col_types = FALSE), by = "topic") |>
  arrange(desc(all))
write_csv(results, "build/S43.csv")
rows43 <- results |> mutate(
  topic = case_when(
    topic == "household" ~ "Households",
    topic == "bee" ~ "BEE", TRUE ~ str_to_title(topic)
  ),
  across(where(is.numeric), ~ paste0(sprintf("%.1f", 100 * .x), "\\%"))
)
render_rows("legacy_policy_speeches.tex", rows43, readLines("data/policy_counts.tex"))

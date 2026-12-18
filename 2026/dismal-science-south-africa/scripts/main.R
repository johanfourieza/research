# Table 1. Journal counts and global regular articles
core <- lookup("prelim_core_sets.csv")
dev <- lookup("prelim_dev_totals.csv")
counts <- bind_rows(core, dev) |>
  filter(period == "1990-2025") |>
  distinct(set, global_regular_articles)
sets <- tibble(
  set = c("top5", "top30_headline", "top50", "dev_economics", "dev_studies"),
  title = c("Top five", "Headline top 30", "Top 50", "Development economics", "Development studies"),
  rule = c("Five general-interest journals", "Next eligible ranked journals", "Filtered top 50, six exclusions", "JDE, EDCC, RDE", "WD, JDS, JAE")
)
jr <- rd("data/journal_rule.csv")
sets$journals <- c(sum(jr$include & !is.na(jr$filtered_rank) & jr$filtered_rank <= 5), sum(jr$set_top30_headline), sum(jr$set_top50), sum(jr$dev_group == "dev_economics", na.rm = TRUE), sum(jr$dev_group == "dev_studies", na.rm = TRUE))
sets <- sets |> left_join(counts, by = "set")
stopifnot(nrow(sets) == 5, identical(as.integer(sets$journals), c(5L, 30L, 44L, 3L, 3L)), !anyNA(sets$global_regular_articles))
write_csv(sets, "build/journal_sets.csv")
save_table("tab_journal_sets_slim.tex", "Journal sets, 1990--2025", "tab:journal_sets",
  sets |> transmute(Set = title, Rule = rule, Journals = f0(journals), Articles = f0(global_regular_articles)),
  spec = "llrr",
  note = "Core sets follow the frozen RePEc ranking and the 65\\% first-affiliation coverage rule. Counts are regular articles. The top-50 set retains 44 journals. Source: journal rule and rebuilt corpus totals."
)

# Table 2. Country participation, sorted by integer Top 30 count
w <- core |>
  filter(period == "1990-2025", set %in% c("top5", "top30_headline", "top50")) |>
  select(cc, country, set, articles, article_equivalents, rank_count) |>
  pivot_wider(names_from = set, values_from = c(articles, article_equivalents, rank_count)) |>
  left_join(core |> filter(set == "top30_headline", period == "2015-2024") |> select(cc, recent = articles), by = "cc") |>
  arrange(rank_count_top30_headline, country)
stopifnot(nrow(w) == 26)
save_table("tab_core_participation.tex", "Participation in core economics journals, 1990--2025", "tab:core_participation",
  w |> transmute(Country = country, `Top 5` = f0(articles_top5), `Frac.` = f1(article_equivalents_top5), `Top 30` = f0(articles_top30_headline), `Frac. 30` = f1(article_equivalents_top30_headline), Rank = f0(rank_count_top30_headline), `Top 50` = f0(articles_top50), `Frac. 50` = f1(article_equivalents_top50), `2015--24` = f0(recent)),
  note = "Articles count papers with a domestic first affiliation; fractional equivalents sum equal author shares. Rank is the top-30 article-count rank among 26 countries. The final column reports top-30 articles in 2015--24. Source: OpenAlex and Crossref regular-article records under the RePEc journal rule."
)

# Table 4. Development journals, with and without JAE
d <- dev |>
  filter(period == "1990-2025", set %in% c("dev_economics", "dev_studies", "dev_studies_without_JAE")) |>
  select(cc, country, set, articles, article_equivalents, rank_count) |>
  pivot_wider(names_from = set, values_from = c(articles, article_equivalents, rank_count)) |>
  arrange(rank_count_dev_economics, country)
save_table("tab_dev_specialisation.tex", "Development economics and development studies, 1990--2025", "tab:dev_specialisation",
  d |> transmute(Country = country, `DE art.` = f0(articles_dev_economics), `DE frac.` = f1(article_equivalents_dev_economics), `DE rank` = f0(rank_count_dev_economics), `DS art.` = f0(articles_dev_studies), `DS frac.` = f1(article_equivalents_dev_studies), `DS rank` = f0(rank_count_dev_studies), `Ex-JAE art.` = f0(articles_dev_studies_without_JAE), `Ex-JAE rank` = f0(rank_count_dev_studies_without_JAE), `DS/DE` = f1(articles_dev_studies / articles_dev_economics), `Ex-JAE/DE` = f1(articles_dev_studies_without_JAE / articles_dev_economics)),
  note = "DE comprises \\emph{JDE}, \\emph{EDCC}, and \\emph{RDE}. DS comprises \\emph{WD}, \\emph{JDS}, and \\emph{JAE}. Both ratios use integer article counts; the final column excludes \\emph{JAE} from DS. Ranks are among 26 countries. Source: OpenAlex and Crossref regular-article records."
)

# Table 5. World percentiles and core citation incidence
a5 <- lookup("A5_country_incidence.csv") |>
  filter(period == "2011-2020") |>
  select(cc, subset, incidence_pct, rank) |>
  pivot_wider(names_from = subset, values_from = c(incidence_pct, rank))
cit <- lookup("citation_levels_by_country.csv") |>
  filter(period == "2011-2020") |>
  inner_join(a5, by = "cc") |>
  arrange(rank_all, country)
stopifnot(nrow(cit) == 26)
save_table("tab_citations.tex", "Citation reach of national economics articles, 2011--20", "tab:citations",
  cit |> transmute(Country = country, `Frac. articles` = f1(Q), `World top 10\\%` = pc(share10), `Rank 10` = f0(rank_share10), `World top 1\\%` = f2(100 * share1), `Rank 1` = f0(rank_share1), `Core-cited (\\%)` = f1(incidence_pct_all), `Core rank` = f0(rank_all), `Non-core (\\%)` = f1(incidence_pct_noncore), `NC rank` = f0(rank_noncore)),
  note = "World percentile shares cover national economics output. Core-cited incidence is the weighted percentage of cited national articles receiving at least one headline-top-30 citation. Non-core excludes cited articles themselves in the top 30. Weights multiply sampling expansion weights by fractional first affiliation; periods use cited-article publication years. Source: OpenAlex national economics records and citation links."
)

# Table 3. Workplace shares within own-country research
own <- own_country()
stopifnot(nrow(own) == 6)
save_table("tab_own_country.tex", "Authorship of own-country research in the headline top 30, 1990--2025", "tab:own_country",
  own |> transmute(Country = target_country, Articles = f0(articles), `Domestic (\\%)` = pc(domestic_share), `Foreign (\\%)` = pc(foreign_share), `Unresolved (\\%)` = pc(unresolved_share)),
  note = paste0("Article-normalised first-affiliation shares; domestic means based in the study country. South Africa retains R1 labels. ", "Comparator labels use the completed three-model majority.")
)

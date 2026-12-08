## Assignment 7 — Part 3: Analyze
## Run in the chen-cecilia.github.io project. Data stays in data/youtube (gitignored).

library(tidyverse)
library(quanteda)
library(quanteda.textstats)
library(quanteda.textplots)

dir_yt <- "data/youtube"

## ---------------------------------------------------------------------------
## 0. Load: one table of comments, pre + post batches
## ---------------------------------------------------------------------------
yt <- bind_rows(
  read_rds(file.path(dir_yt, "comments_pre.rds"))  |> mutate(batch = "pre"),
  read_rds(file.path(dir_yt, "comments_post.rds")) |> mutate(batch = "post")
) |>
  mutate(is_reply     = !is.na(parent_id),
         published_at = as_datetime(published_at),
         date         = as.Date(published_at),
         # period by when the COMMENT was written, not when the video came out
         period       = if_else(date <= as.Date("2026-11-03"), "before", "after"),
         like_count   = as.numeric(like_count))

## Replies come back WITHOUT video_id / channel -> borrow them from the parent comment
parents <- yt |>
  filter(!is_reply) |>
  distinct(parent_id = comment_id, p_video = video_id,
           p_channel = channel, p_title = video_title)
yt <- yt |>
  left_join(parents, by = "parent_id") |>
  mutate(video_id    = coalesce(video_id, p_video),
         channel     = coalesce(channel, p_channel),
         video_title = coalesce(video_title, p_title)) |>
  select(-p_video, -p_channel, -p_title)
count(yt, is_reply, missing_channel = is.na(channel))   # expect no TRUE in missing_channel

glimpse(yt)          # check: comment_id, text_original, channel, like_count ...
nrow(yt)             # expect 3600 + 3414 = 7014
count(yt, batch, period)

## ---------------------------------------------------------------------------
## 3a. Describe the collection before the text
## ---------------------------------------------------------------------------

## i. Comments received vs. reported, per video
stats <- bind_rows(
  read_rds(file.path(dir_yt, "election_videos_pre_stats.rds")),
  read_rds(file.path(dir_yt, "election_videos_post_stats.rds"))
) |>
  distinct(video_id, .keep_all = TRUE) |>
  select(video_id, reported = comment_count) |>
  mutate(reported = as.numeric(reported))

recv <- yt |>
  count(batch, channel, video_id, name = "received") |>
  left_join(stats, by = "video_id") |>
  mutate(gap = reported - received)
print(recv, n = Inf)                   # gap > 0 mostly = our 300 cap

## ii. Log status
logs <- bind_rows(
  read_csv(file.path(dir_yt, "collection_log_pre.csv"), show_col_types = FALSE)  |> mutate(batch = "pre"),
  read_csv(file.path(dir_yt, "collection_log_post.csv"), show_col_types = FALSE) |> mutate(batch = "post")
)
count(logs, batch, status)

## iii. Replies and likes
yt |> group_by(channel) |> summarise(n = n(), reply_share = mean(is_reply))

like_top1 <- yt |>
  arrange(desc(like_count)) |>
  mutate(top1 = row_number() <= ceiling(0.01 * n())) |>
  summarise(share_likes_top1pct = sum(like_count[top1]) / sum(like_count))
like_top1

## iv. Authorship concentration and duplicates (counts only, no names)
auth <- yt |> count(author_name, sort = TRUE)          # stays in memory, never printed
top10 <- ceiling(0.10 * nrow(auth))
sum(auth$n[1:top10]) / nrow(yt)                        # share from top 10% authors
max(auth$n)                                            # most comments by one author
sum(duplicated(yt$text_original))                      # exact duplicate texts

## ---------------------------------------------------------------------------
## 3b. Read, then count (quanteda)
## ---------------------------------------------------------------------------
dir.create("images", showWarnings = FALSE)

## i. Corpus — unit = one COMMENT (top-level or reply)
corp <- yt |>
  select(comment_id, text_original, channel_title = channel, video_id,
         is_reply, like_count, date, period) |>
  corpus(docid_field = "comment_id", text_field = "text_original")
summary(corp, n = 3)

## Cleaning: drop URLs, punctuation, symbols (this removes emoji), @mentions, stopwords
toks <- tokens(corp, remove_punct = TRUE, remove_url = TRUE, remove_symbols = TRUE) |>
  tokens_remove("@*") |>
  tokens_tolower()

## ii. kwic — READ before counting. Saved to CSV so you can read 20 lines each.
kw <- kwic(tokens(corp), pattern = c("democrat*", "republican*", "trump", "vote*", "ballot*"),
           window = 7)
set.seed(6302)
kw_read <- as_tibble(kw) |>
  mutate(pattern = as.character(pattern)) |>
  group_by(pattern) |>
  slice_sample(n = 20) |>
  ungroup() |>
  select(pattern, pre, keyword, post) |>
  mutate(what_is_it_doing = "")      # fill in: party / candidate / process / grievance / other
if (!file.exists("data/youtube/kwic_read20.csv")) write_csv(kw_read, "data/youtube/kwic_read20.csv")   # never overwrite hand-read file
count(as_tibble(kw), pattern)        # how many hits per word

## iii. Phrases as features
my_phrases <- c("house majority", "senate race", "early voting", "mail in", "election fraud",
                "vote blue", "blue wave")     # two phrases added after kwic reading + collocations
toks_c <- toks |> tokens_compound(phrase(my_phrases))
dfm_c <- toks_c |> tokens_remove(stopwords("en")) |> dfm()
topfeatures(dfm_c, 30)
topfeatures(dfm_c[, str_detect(featnames(dfm_c), "_")], 20)   # compounds that occur

## iv. Keyness: each channel vs the other two, then before vs after
key_plot <- function(target, groups, file) {
  ks <- dfm_c |> dfm_group(groups = groups) |> textstat_keyness(target = target)
  p <- textplot_keyness(ks, n = 15)
  ggsave(file, p, width = 8, height = 6)
  head(ks, 15)
}
key_plot("cnn",  docvars(dfm_c, "channel_title"), "images/a7_key_cnn.png")
key_plot("nbc",  docvars(dfm_c, "channel_title"), "images/a7_key_nbc.png")
key_plot("wfaa", docvars(dfm_c, "channel_title"), "images/a7_key_wfaa.png")
key_plot("after", docvars(dfm_c, "period"),       "images/a7_key_period.png")

## v. Sentiment with LSD2015 (negative / positive keys)
lsd <- data_dictionary_LSD2015[1:2]
sent <- toks |> tokens_lookup(lsd) |> dfm()
sent_df <- convert(sent, to = "data.frame") |>
  as_tibble() |>
  bind_cols(docvars(sent) |> as_tibble() |> select(channel_title, period)) |>
  mutate(dict_label = case_when(positive > negative ~ "positive",
                                negative > positive ~ "negative",
                                TRUE ~ "neither"))
sent_tab <- sent_df |>
  group_by(channel_title, period) |>
  summarise(n = n(),
            tone = (sum(positive) - sum(negative)) / (sum(positive) + sum(negative)),
            share_neg = mean(dict_label == "negative"), .groups = "drop")
sent_tab
p_sent <- ggplot(sent_tab, aes(channel_title, tone, fill = period)) +
  geom_col(position = "dodge") +
  labs(x = NULL, y = "Net tone (pos - neg) / (pos + neg)", title = "LSD2015 tone by channel and period")
ggsave("images/a7_sentiment.png", p_sent, width = 7, height = 4.5)

## Validation sample: 40 random comments -> YOU fill my_label in the CSV
set.seed(40)
hand <- sent_df |>
  select(doc_id, channel_title, period, dict_label) |>
  slice_sample(n = 40) |>
  left_join(yt |> select(doc_id = comment_id, text = text_original), by = "doc_id") |>
  mutate(my_label = "")              # positive / negative / neither
if (!file.exists("data/youtube/handcode40.csv")) write_csv(hand, "data/youtube/handcode40.csv")      # never overwrite hand codes

## --- After hand-coding: agreement with the dictionary ---
## NOTE (2026-12-07): the coded file was overwritten by a rerun of this script before the
## guard above was added. Results from the coded run (40 comments, set.seed(40)):
##   dictionary x human: neg/neg 16, neg/nei 2, neg/pos 1 | nei/neg 5, nei/nei 5, nei/pos 3 |
##                       pos/neg 3, pos/nei 3, pos/pos 2
##   raw agreement 0.575, Cohen's kappa 0.296
## Excel saved the file in Mac encoding, so read it with locale(encoding = "macintosh")
hand_done <- read_csv("data/youtube/handcode40.csv",
                      locale = locale(encoding = "macintosh"), show_col_types = FALSE) |>
  mutate(my_label = str_to_lower(str_trim(my_label)),
         my_label = case_when(
           str_detect(my_label, "mock") ~ "negative",   # coder note: looks positive, actually mocking
           str_starts(my_label, "neg")  ~ "negative",
           str_starts(my_label, "pos")  ~ "positive",
           str_starts(my_label, "nei")  ~ "neither"))   # includes the "neihter" typo
count(hand_done, my_label)                              # expect 3 labels, no NA

agree_tab <- table(dictionary = hand_done$dict_label, human = hand_done$my_label)
agree_tab
mean(hand_done$dict_label == hand_done$my_label)         # raw agreement

## Cohen's kappa by hand: (observed - chance) / (1 - chance)
p_o <- sum(diag(agree_tab)) / sum(agree_tab)
p_e <- sum(rowSums(agree_tab) * colSums(agree_tab)) / sum(agree_tab)^2
kappa <- (p_o - p_e) / (1 - p_e)
kappa

## --- Find candidate phrases: most frequent 2-word collocations ---
colloc <- toks |>
  tokens_remove(stopwords("en"), padding = TRUE) |>
  textstat_collocations(size = 2, min_count = 15)
colloc |> arrange(desc(count)) |> select(collocation, count) |> head(30)

## --- kwic reading tally (my 100 hand-read lines) ---
kw_done <- read_csv("data/youtube/kwic_read20.csv", show_col_types = FALSE) |>
  mutate(use = str_to_lower(str_trim(what_is_it_doing)),
         use = case_when(use == "progress" ~ "process",
                         str_detect(use, "candidate") & str_detect(use, "party") ~ "candidate",
                         TRUE ~ use))
kw_tally <- kw_done |> count(pattern, use) |> pivot_wider(names_from = use, values_from = n, values_fill = 0)
kw_tally

## --- Do the two new phrases change before vs after? ---
toks_c2 <- toks |> tokens_compound(phrase(my_phrases))
dfm_c2 <- dfm(toks_c2)
dfm_c2 |> dfm_select(c("vote_blue", "blue_wave", "mail_in", "election_fraud", "early_voting", "senate_race", "house_majority")) |>
  dfm_group(groups = period) |> convert(to = "data.frame")

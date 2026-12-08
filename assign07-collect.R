library(tuber)
library(tidyverse)

# 选举前 · 按相关度
mt_rel <- yt_search(term = "US midterm election",
                    published_after  = "2026-09-01T00:00:00Z",
                    published_before = "2026-10-28T00:00:00Z",
                    order = "relevance", max_results = 100)

# 选举前 · 按观看数
mt_view <- yt_search(term = "US midterm election",
                     published_after  = "2026-09-01T00:00:00Z",
                     published_before = "2026-10-28T00:00:00Z",
                     order = "viewCount", max_results = 100)

# 马上存下来，以后不用再搜
dir.create("data/youtube", recursive = TRUE, showWarnings = FALSE)
write_rds(mt_rel,  "data/youtube/search_pre_relevance.rds")
write_rds(mt_view, "data/youtube/search_pre_viewcount.rds")

# 看看拿到了什么
class(mt_rel)
nrow(mt_rel)
nrow(mt_view)

# i. 两份名单重合了多少？各被哪些频道占据？
length(intersect(mt_rel$video_id, mt_view$video_id))
count(mt_rel,  channel_title, sort = TRUE) |> head(5)
count(mt_view, channel_title, sort = TRUE) |> head(5)

# ii. YouTube 说一共有多少 vs 实际给了你多少
attr(mt_rel, "total_results")

# iii. 有没有重复的视频
sum(duplicated(mt_rel$video_id))
sum(duplicated(mt_view$video_id))

# 频道 ID（都以 UC 开头）
nbc_id <- "UCeY0bbntWzzVIaj2z3QigXg"          # NBC News，老师脚本里给的

cnn_id <- mt_view |>                           # CNN：从刚才的表里拿
  filter(channel_title == "CNN") |>
  pull(channel_id) |>
  unique()
cnn_id

wfaa <- yt_search(term = "WFAA", type = "channel", max_results = 5)   # 花 1 次 search
wfaa |> select(channel_title, channel_id)
               
# 两个 WFAA 候选，查一下哪个是本台
wfaa_check <- get_channel_details(channel_ids = c("UCBu0KdNokE4MqdkacvH37_A",
                                                                 "UCNizTu1C-QhwEIu8C3v56Vg"))
wfaa_check |> select(title, subscriber_count, video_count)
               
# 三个频道放进一个带名字的 vector（就是「六种对象」里的 named vector！）
ch_ids <- c(nbc  = "UCeY0bbntWzzVIaj2z3QigXg",
            cnn  = "UCupvZG-5ko_eiXAupbDfxWw",
            wfaa = "UCBu0KdNokE4MqdkacvH37_A")

# 频道基本信息
ch_info <- get_channel_details(channel_ids = ch_ids)
ch_info |> select(title, subscriber_count, video_count)

# 先试 NBC：往回翻 2000 个视频，看能翻到哪一天
nbc_v <- list_channel_videos(ch_ids["nbc"], max_results = 2000) |>
  mutate(date = as.Date(video_published_at))
write_rds(nbc_v, "data/youtube/channel_nbc_uploads.rds")
range(nbc_v$date)

get_uploads <- function(id) {
  list_channel_videos(id, max_results = 7000) |>
    mutate(date = as.Date(video_published_at))
}

nbc_v  <- get_uploads(ch_ids["nbc"])
cnn_v  <- get_uploads(ch_ids["cnn"])
wfaa_v <- get_uploads(ch_ids["wfaa"])

write_rds(nbc_v,  "data/youtube/channel_nbc_uploads.rds")
write_rds(cnn_v,  "data/youtube/channel_cnn_uploads.rds")
write_rds(wfaa_v, "data/youtube/channel_wfaa_uploads.rds")

range(nbc_v$date); range(cnn_v$date); range(wfaa_v$date)

wfaa_v <- list_channel_videos(ch_ids["wfaa"], max_results = 9000) |>
  mutate(date = as.Date(video_published_at))
write_rds(wfaa_v, "data/youtube/channel_wfaa_uploads.rds")
range(wfaa_v$date)

pattern <- "midterm|election|senate|house race|ballot"

pick_election <- function(v) {
  v |>
    filter(date >= as.Date("2026-09-01"),
           date <= as.Date("2026-10-27"),
           str_detect(str_to_lower(title), pattern))
}

nbc_e  <- pick_election(nbc_v)
cnn_e  <- pick_election(cnn_v)
wfaa_e <- pick_election(wfaa_v)

nrow(nbc_e); nrow(cnn_e); nrow(wfaa_e)

# 选举前这段时间，每个频道一共发了多少个视频？选举视频占几成？
pre_window <- function(v) filter(v, date >= as.Date("2026-09-01"),
                                 date <= as.Date("2026-10-27"))
nrow(nbc_e)  / nrow(pre_window(nbc_v))
nrow(cnn_e)  / nrow(pre_window(cnn_v))
nrow(wfaa_e) / nrow(pre_window(wfaa_v))

# §2c i：频道路线找到的选举视频，搜索路线找到过几个？
searched <- union(mt_rel$video_id, mt_view$video_id)
sum(nbc_e$video_id  %in% searched)
sum(cnn_e$video_id  %in% searched)
sum(wfaa_e$video_id %in% searched)

set.seed(6302)
# 留下的：真的都跟选举有关吗？（会不会太宽）
wfaa_e |> slice_sample(n = 20) |> pull(title)

# 扔掉的：有没有跟选举有关却被漏掉的？（会不会太窄）
pre_window(wfaa_v) |>
  filter(!video_id %in% wfaa_e$video_id) |>
  slice_sample(n = 20) |>
  pull(title)

pre_window(wfaa_v) |>
  filter(!video_id %in% wfaa_e$video_id,
         str_detect(str_to_lower(title), "vote|voter|poll|campaign|candidate|governor|congress")) |>
  pull(title) |>
  head(20)

pattern2 <- "midterm|election|senate|house race|ballot|early voting|voter|polling|campaign|candidate"

pick2 <- function(v) {
  pre_window(v) |> filter(str_detect(str_to_lower(title), pattern2))
}
nrow(pick2(nbc_v)); nrow(pick2(cnn_v)); nrow(pick2(wfaa_v))

elec <- bind_rows(nbc = pick2(nbc_v), cnn = pick2(cnn_v), wfaa = pick2(wfaa_v),
                  .id = "channel")
nrow(elec)

stats <- get_video_stats(unique(elec$video_id))
elec_stats <- elec |> left_join(stats, by = "video_id")
write_rds(elec_stats, "data/youtube/election_videos_pre_stats.rds")

targets <- elec_stats |>
  filter(comment_count > 0) |>
  group_by(channel) |>
  slice_max(comment_count, n = 4) |>
  ungroup()
targets |> select(channel, title, comment_count)

collect_comments <- function(video_id, n_max = 300) {
  status <- "ok"
  out <- tryCatch(
    withCallingHandlers(
      get_all_comments(video_id, max_results = n_max),
      tuber_comments_disabled = function(w) {
        status <<- "disabled"; invokeRestart("muffleWarning")
      },
      tuber_no_comments = function(w) {
        if (status == "ok") status <<- "none"; invokeRestart("muffleWarning")
      }),
    error = function(e) e)
  Sys.sleep(1)
  if (inherits(out, "error")) {
    return(list(data = NULL,
                log  = tibble(video_id, status = "error", n = 0L,
                              message = conditionMessage(out))))
  }
  list(data = as_tibble(out),
       log  = tibble(video_id, status, n = nrow(out), message = NA_character_))
}

# 12 videos, one at a time
runs <- map(targets$video_id, collect_comments, .progress = TRUE)

# Two tables: the log (did each video succeed) + the comments themselves
yt_log <- map(runs, "log") |> list_rbind() |>
  mutate(collected_at = format(Sys.time(), tz = "UTC", usetz = TRUE))
yt_comments <- map(runs, "data") |> list_rbind() |>
  left_join(targets |> select(video_id, channel, video_title = title), by = "video_id")

write_csv(yt_log, "data/youtube/collection_log_pre.csv")
write_rds(yt_comments, "data/youtube/comments_pre.rds")

yt_log |> select(status, n)
nrow(yt_comments)

manifest <- list(
  source       = "YouTube Data API v3 via tuber",
  tuber        = as.character(packageVersion("tuber")),
  collected_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
  search       = list(term = "US midterm election",
                      orders = c("relevance", "viewCount"),
                      published_after = "2026-09-01", published_before = "2026-10-28"),
  channels     = ch_ids,
  title_filter = pattern2,
  selection    = "Top 4 videos per channel by comment_count (pre-election window); max 300 comments each",
  n_videos     = nrow(targets),
  n_comments   = nrow(yt_comments),
  retention    = "Delete within 30 days (YouTube API Developer Policies III.E.4)",
  delete_by    = format(Sys.Date() + 30)
)
jsonlite::write_json(manifest, "data/youtube/manifest_pre.json",
                     auto_unbox = TRUE, pretty = TRUE)
manifest$delete_by

now_utc <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

post_rel  <- yt_search(term = "US midterm election",
                       published_after = "2026-11-04T00:00:00Z", published_before = now_utc,
                       order = "relevance", max_results = 100)
post_view <- yt_search(term = "US midterm election",
                       published_after = "2026-11-04T00:00:00Z", published_before = now_utc,
                       order = "viewCount", max_results = 100)
write_rds(post_rel,  "data/youtube/search_post_relevance.rds")
write_rds(post_view, "data/youtube/search_post_viewcount.rds")

length(intersect(post_rel$video_id, post_view$video_id))
count(post_view, channel_title, sort = TRUE) |> head(5)

# 选举后：11 月 4 日到今天，用同一条标题规则
pick_post <- function(v) {
  v |> filter(date >= as.Date("2026-11-04"),
              str_detect(str_to_lower(title), pattern2))
}
elec_post <- bind_rows(nbc = pick_post(nbc_v), cnn = pick_post(cnn_v),
                       wfaa = pick_post(wfaa_v), .id = "channel")
count(elec_post, channel)

stats_post <- get_video_stats(unique(elec_post$video_id))
elec_post_stats <- elec_post |> left_join(stats_post, by = "video_id")
write_rds(elec_post_stats, "data/youtube/election_videos_post_stats.rds")

targets_post <- elec_post_stats |>
  filter(comment_count > 0) |>
  group_by(channel) |>
  slice_max(comment_count, n = 4) |>
  ungroup()
targets_post |> select(channel, title, comment_count)

runs_post <- map(targets_post$video_id, collect_comments, .progress = TRUE)

log_post <- map(runs_post, "log") |> list_rbind() |>
  mutate(collected_at = format(Sys.time(), tz = "UTC", usetz = TRUE))
comments_post <- map(runs_post, "data") |> list_rbind() |>
  left_join(targets_post |> select(video_id, channel, video_title = title), by = "video_id")

write_csv(log_post, "data/youtube/collection_log_post.csv")
write_rds(comments_post, "data/youtube/comments_post.rds")

log_post |> select(status, n)
nrow(comments_post)

manifest_post <- list(
  source       = "YouTube Data API v3 via tuber",
  tuber        = as.character(packageVersion("tuber")),
  collected_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
  search       = list(term = "US midterm election",
                      orders = c("relevance", "viewCount"),
                      published_after = "2026-11-04", published_before = now_utc),
  channels     = ch_ids,
  title_filter = pattern2,
  selection    = "Top 4 videos per channel by comment_count (post-election window, 2026-11-04 to collection date); max 300 comments each",
  n_videos     = nrow(targets_post),
  n_comments   = nrow(comments_post),
  retention    = "Delete within 30 days (YouTube API Developer Policies III.E.4)",
  delete_by    = format(Sys.Date() + 30)
)
jsonlite::write_json(manifest_post, "data/youtube/manifest_post.json",
                     auto_unbox = TRUE, pretty = TRUE)
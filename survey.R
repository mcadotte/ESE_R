##Analysis of author survey
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(patchwork)
library(tidytext)
library(ggwordcloud)

dat<-read.csv("data/ESE_survey_noID.csv")

#Role matrix
Roles <- dat |>
  select(ID, Role) |>
  mutate(Role = str_squish(Role)) |>
  filter(!is.na(Role), Role != "") |>
  separate_rows(Role, sep = "\\s*;\\s*") |>
  mutate(Role = str_trim(Role)) |>
  filter(Role != "") |>
  mutate(value = 1L) |>
  distinct(ID, Role, .keep_all = TRUE) |>
  pivot_wider(names_from = Role,values_from = value,values_fill = 0 )

colnames(Roles)<-c("ID","Management","Student","Government","Academic",
  "Policy","Consultancy", "Env. services","Veterinary","Government2")

apply(Roles,2,sum)

Roles$Government[Roles$Government2==1]<-1

Roles <- Roles |> select(-Government2)

Role_sum <- apply(Roles[2:ncol(Roles)],2,sum)

Num_role <- apply(Roles[2:ncol(Roles)],1,sum)

p1 <- ggplot(data.frame(Role = names(Role_sum), Count = unname(Role_sum)),
  aes(x = Count, y = reorder(Role, Count))) +
  geom_col(colour="#577565",fill="#8ebda4") +
  labs(x = "Number of respondents", y = NULL)+
  theme_minimal()

p2 <- ggplot(data.frame(Num_role = Num_role), aes(x = Num_role)) +
  geom_histogram(binwidth = 1, center = 0,colour="#577565",fill="#8ebda4") +
  labs(x = "Number of roles", y = "Number of respondents")+
  theme_minimal()

p_o<-(p1 | p2)+
  plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(face = "bold", size = 16),
    plot.tag.position = c(0, 1.0))


ggsave("out/respondents.pdf", p_o, width = 7, height = 3.5)

PRE <- dat[,c(1,4:10)]
POST <- dat[,c(1,13:19)]
rename <- c("Change management","Impact policy", "Influence science",
  "Benefit people","Colleague attention","News coverage", "Other")
names(PRE)[2:8]<-rename
names(POST)[2:8]<-rename

#Likert scale
likert_counts <- bind_rows(PRE = PRE, POST = POST, .id = "Period") |>
  pivot_longer(cols = -c(ID, Period),names_to = "Item",values_to = "Rating") |>
  filter(!is.na(Rating)) |>
  mutate(Period = factor(Period, levels = c("PRE", "POST")),
    Item = factor(Item, levels = rev(setdiff(names(PRE), "ID"))),
    Rating = factor(Rating, levels = 1:5)) |>
  count(Period, Item, Rating)

# Plot the response distributions
lik<-ggplot(likert_counts, aes(x = n, y = Item, fill = Rating)) +
  geom_col(position = position_fill(reverse = TRUE)) +
  facet_wrap(vars(Period), nrow = 1) +
  scale_x_continuous(breaks = seq(0, 1, by = 0.25),
    labels = function(x) paste0(100 * x, "%")) +
  scale_fill_brewer(palette = "BrBG", drop = FALSE) +
  labs(x = "Share of responses", y = NULL, fill = "Rating") +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("out/Likert.pdf", lik, width = 7, height = 3.5)

#Likert difference
impact_change <- PRE |>
  pivot_longer(-ID, names_to = "Impact", values_to = "Pre") |>
  inner_join(
    POST |> pivot_longer(-ID, names_to = "Impact", values_to = "Post"),
    by = c("ID", "Impact"),
    relationship = "one-to-one") |>
  filter(!is.na(Pre), !is.na(Post)) |>
  summarise(mean_change = mean(Post - Pre),
    se_change = sd(Post - Pre) / sqrt(n()),n_pairs = n(),.by = Impact) |>
  mutate(
    margin = qt(0.975, df = n_pairs - 1) * se_change,
    ci_lower = mean_change - margin,
    ci_upper = mean_change + margin) |>
  select(-margin)

 LD <- ggplot(impact_change, aes(x = mean_change, y = reorder(Impact, mean_change))) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper),
    orientation = "y", width = 0.18, colour = "#577565") +
  geom_point(size = 3,colour="#577565") +
   scale_y_discrete(expand = expansion(add = c(0.6, 1.35))) +
    annotate("segment", x = 0, xend = -0.9, y = 7 + 0.95, yend = 7 + 0.95,
      arrow = arrow(length = unit(3, "mm"), type = "open")) +
    annotate("text", x = -0.05, y = 7 + 0.55, hjust = 1,
      label = "Less impact than anticipated", size = 3.5)+
  labs(x = "Mean change in rating (Post - Pre publication)", y = NULL,
    caption = "Error bars: 95% confidence intervals") +
  theme_minimal()

ggsave("out/Likert_diff.pdf", LD, width = 5.5, height = 4)



#make word clouds for free-form boxes
cloud_counts <- dat |>
  select(ID, Pre_other_elab, Why_ESE, Post_other_elab) |>
  pivot_longer(-ID, names_to = "question", values_to = "response") |>
  mutate(response = trimws(response)) |>
  filter(!is.na(response), !tolower(response) %in% c("", "na", "n/a", "none")) |>
  unnest_tokens(word, response) |>
  filter(nchar(word) > 1, grepl("[[:alpha:]]", word)) |>
  anti_join(distinct(stop_words, word), by = "word") |>
  distinct(question, ID, word) |>
  count(question, word, name = "respondents", sort = TRUE)

plot_survey_cloud <- function(column,X) {
  words <- cloud_counts |>
    filter(question == column, respondents >= 2) |>
    arrange(desc(respondents), word) |>
    slice_head(n = 25)

  ggplot(words, aes(label = word, size = respondents)) +
    geom_text_wordcloud_area(seed = 6827,colour = "#577565") +
    scale_size_area(max_size = 16, limits = c(0, max(cloud_counts$respondents))) +
    labs(title = X) +
    theme_void()
}

w1<-plot_survey_cloud("Pre_other_elab",X = "Hoped for impact (pre)")
w2<-plot_survey_cloud("Why_ESE",X = "Why chose ESE")
w3<-plot_survey_cloud("Post_other_elab",X = "Realized impact (post)")

w_out<-(w1/ w2/ w3)

ggsave("out/wordclouds.pdf", w_out, width = 6, height = 6)

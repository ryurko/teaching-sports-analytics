# PURPOSE: Explore survey results and create relevant figures for manuscript

library(tidyverse)

# Load clean survey data -------------------------------------------------

survey_data <- read_csv("data/clean-survey-responses.csv")

# Basics about course background -----------------------------------------

# How many unique schools:
length(unique(survey_data$school))
# [1] 31

survey_data |>
  group_by(school) |>
  count() |>
  arrange(desc(n)) |>
  filter(n > 1)
#   school                            n
#   <chr>                         <int>
# 1 UNC Charlotte                     3
# 2 Carnegie Mellon University        2
# 3 Rice University                   2
# 4 SMU                               2
# 5 Trinity University (TX)           2
# 6 University of Texas at Austin     2

# Unique dept names (this is probably ugly)
unique(survey_data$dept)
# [1] "Statistics"
#  [2] "Department of Kinesiology & Health Education"
#  [3] "Statistics & Data Science"
#  [4] "Complex Network Analysis MS Program (university-level interdisciplinary program)"
#  [5] "Statistical & Data Sciences"
#  [6] "Business (Data Analytics)"
#  [7] "Mathematics"
#  [8] "Mathematics and Science"
#  [9] "Mathematical Sciences"
# [10] "Kinesiology"
# [11] "Department of Statistics"
# [12] "School of Business, Dept. of Marketing, Sport Management Program"
# [13] "\"Discovery Seminar\" (a first-semester undergrad seminar in the faculty's area of expertise; not tied to specific department)"
# [14] "Statistics and Operations Research"
# [15] "Department of Mathematics"
# [16] "Business Analytics"
# [17] "Department of Statistics & Data Science"
# [18] "Statistics and Data Sciences"
# [19] "Sport Management"

# Since this will be targeted towards stats ds ed journal, will create a similar
# figure to Fig 3 in Branson et al that displays the count of course type by whether or not
# it is taught by a statistics and/or data science department

# Should also report in the paper how many are taught by sports management, along with mentioning
# of the other types (eg Kinesiology)

survey_data <- survey_data |>
  mutate(
    is_stats = as.numeric(str_detect(tolower(dept), "stat")),
    is_ds = as.numeric(str_detect(tolower(dept), "data sci")),
    is_sm = as.numeric(str_detect(tolower(dept), "sport man"))
  )

table(survey_data$is_stats)
#  0  1
# 20 18
table(survey_data$is_ds)
#  0  1
# 30  8
table(survey_data$is_sm)
#  0  1
# 35  3
# only 3 sport management classes

# View the course level
table(survey_data$course_level)
#  Graduate           Undergraduate Undergraduate, Graduate
#         4                      28                       6
table(survey_data$course_level) / nrow(survey_data)
#  Graduate           Undergraduate Undergraduate, Graduate
# 0.1052632               0.7368421               0.1578947

# Create the same visual as Fig 3:
dept_level_bars <- survey_data |>
  mutate(
    is_stat_ds = pmax(is_stats, is_ds),
    course_level = recode_values(
      course_level,
      "Undergraduate" ~ "Undergraduate-only",
      "Graduate" ~ "Graduate-only",
      "Undergraduate, Graduate" ~ "Both"
    )
  ) |>
  group_by(course_level, is_stat_ds) |>
  summarize(n_classes = n(), .groups = "drop") |>
  mutate(
    course_level = fct_relevel(
      course_level,
      "Undergraduate-only",
      "Graduate-only",
      "Both"
    )
  ) |>
  ggplot(aes(
    x = course_level,
    y = n_classes,
    fill = as.factor(is_stat_ds)
  )) +
  geom_bar(stat = "identity", position = "dodge") +
  ggthemes::scale_fill_colorblind(labels = c("No", "Yes")) +
  scale_y_continuous() +
  labs(
    x = "Student-level",
    y = "Number of classes",
    fill = "Taught by statistics and/or data science department?"
  ) +
  theme_light() +
  theme(legend.position = "bottom")
dept_level_bars
cowplot::save_plot(
  "figs/dept_level_bars.pdf",
  dept_level_bars,
  ncol = 1,
  nrow = 1
)

# See that roughly half are stats/ds for undergrad or both, while most of
# grad are from stat/ds
# A tibble: 6 × 4
#   course_level       is_stat_ds n_classes prop_classes
#   <fct>                   <dbl>     <int>        <dbl>
# 1 Both                        0         4       0.105
# 2 Both                        1         2       0.0526
# 3 Graduate-only               0         1       0.0263
# 4 Graduate-only               1         3       0.0789
# 5 Undergraduate-only          0        13       0.342
# 6 Undergraduate-only          1        15       0.395

# Make a summary about prereqs, first by making a helper function to
# process multi-select options
process_multi_select <- function(data, column_name) {
  data |>
    select(all_of(column_name)) |>
    drop_na() |>
    # Split by comma only if it's NOT inside parentheses
    mutate(choices = str_split(!!sym(column_name), ",(?![^()]*\\))")) |>
    unnest(choices) |>
    mutate(choices = str_trim(choices)) |>
    filter(choices != "") |>
    count(choices, name = "count") |>
    mutate(pct = count / nrow(data)) |>
    arrange(desc(count))
}

# Make the list of the predefined selections (adding Excel):
prereq_list <- c(
  "None (it's an introductory course).",
  "Introductory statistics / data science course",
  "Calculus",
  "Linear algebra",
  "Linear regression",
  "Machine learning fundamentals",
  "Mathematical statistics (undergraduate level)",
  "Calculus-based probability theory",
  "Basic R programming",
  "Basic Python programming",
  "Familiarity with Excel"
)

prereq_summary <- survey_data |>
  process_multi_select("prereq") |>
  # clean up to merge the excel together
  mutate(
    choices = ifelse(
      str_detect(choices, "Excel"),
      "Familiarity with Excel",
      choices
    ),
    choices = ifelse(choices %in% prereq_list, choices, "Other")
  ) |>
  group_by(choices) |>
  summarize(count = sum(count), .groups = "drop") |>
  # Add 1 to Basic R programming due to the intermediate input:
  mutate(
    count = ifelse(choices == "Basic R programming", count + 1, count),
    pct = count / nrow(survey_data),
    choices = str_remove(choices, "\\.")
  )

# Make a bar chart for prereqs
prereq_bars <- prereq_summary |>
  filter(choices != "Other") |>
  mutate(choices = fct_reorder(choices, count)) |>
  ggplot(aes(x = choices, y = pct)) +
  geom_bar(stat = "identity", fill = "dodgerblue", color = "white") +
  scale_y_continuous(labels = scales::percent) +
  coord_flip() +
  theme_light() +
  labs(x = "", y = "Percentage of courses with prerequisite")
prereq_bars
cowplot::save_plot(
  "figs/prereq_bars.pdf",
  prereq_bars,
  ncol = 1,
  nrow = 1
)

# Create summaries for each of the years and how often variables:
# (feels better for tables)
years_summary <- survey_data |>
  group_by(years_offered) |>
  count() |>
  mutate(pct = n / nrow(survey_data)) |>
  ungroup()
years_summary
# # A tibble: 4 × 3
#   years_offered         n   pct
#   <chr>             <int> <dbl>
# 1 0-1 years            12 0.316
# 2 2-3 years            10 0.263
# 3 4-6 years             7 0.184
# 4 more than 6 years     9 0.237

# Create a cumulative version display:
years_bars <- years_summary |>
  arrange(desc(years_offered)) |>
  mutate(years_offered = fct_rev(years_offered), cum_pct = cumsum(pct)) |>
  ggplot(aes(x = years_offered, y = cum_pct)) +
  geom_col(fill = "dodgerblue", color = "white") +
  scale_y_continuous(
    labels = scales::percent,
    limits = c(0, 1.05),
    expand = c(0, 0)
  ) +
  labs(
    #title = "Cumulative percentage of courses offered over time",
    x = "Years offered",
    y = "Cumulative percentage"
  ) +
  theme_light()
years_bars
cowplot::save_plot(
  "figs/years_offered_bars.pdf",
  years_bars,
  ncol = 1,
  nrow = 1
)

how_often_summary <- survey_data |>
  group_by(how_often) |>
  count() |>
  mutate(pct = n / nrow(survey_data) * 100)
how_often_summary
#   how_often                                 n   pct
#   <chr>                                 <int> <dbl>
# 1 Every other year                          8 21.1
# 2 Every semester                            7 18.4
# 3 Less frequently than every other year     3  7.89
# 4 Once a year                              20 52.6

# Display class size as bar chart (vertical bars to be like histogram)
class_size_bars <- survey_data |>
  mutate(
    ave_class_size = str_remove(ave_class_size, " students"),
    ave_class_size = fct_relevel(
      ave_class_size,
      "Fewer than 10",
      "10-19",
      "20-29",
      "30-49",
      "50-99",
      "100 or more"
    )
  ) |>
  group_by(ave_class_size) |>
  count() |>
  mutate(prop = n / nrow(survey_data)) |>
  ggplot(aes(x = ave_class_size, y = prop)) +
  geom_bar(stat = "identity", fill = "dodgerblue", color = "white") +
  scale_y_continuous(labels = scales::percent) +
  theme_light() +
  labs(x = "Average number of students in class", y = "Percentage of courses")
class_size_bars
cowplot::save_plot(
  "figs/class_size_bars.pdf",
  class_size_bars,
  ncol = 1,
  nrow = 1
)

# Target audience? Following similar structure to prereq
target_list <- c(
  "Statistics and/or Data Science majors",
  "Sports Analytics majors",
  "Computer Science majors",
  "Business or Economics majors",
  "First year undergraduate students (e.g., freshman seminar)",
  "Students interested in working in sports analytics",
  "Students getting exposure in sports analytics",
  # Adding sports management majors due to frequency
  "Sports Management majors"
)

target_summary <- survey_data |>
  process_multi_select("target_audience") |>
  # clean up to merge the excel together
  mutate(
    choices = ifelse(
      str_detect(tolower(choices), "sport man"),
      "Sports Management majors",
      choices
    ),
    choices = ifelse(choices %in% target_list, choices, "Other")
  ) |>
  group_by(choices) |>
  summarize(count = sum(count), .groups = "drop") |>
  mutate(pct = count / nrow(survey_data), choices = str_remove(choices, "\\."))

# Make a bar chart for target audience
target_perc_bars <- target_summary |>
  filter(choices != "Other") |>
  mutate(
    choices = replace_values(
      choices,
      "First year undergraduate students (eg., freshman seminar)" ~ "First year undergraduate students"
    ),
    choices = fct_reorder(choices, count)
  ) |>
  ggplot(aes(x = choices, y = pct)) +
  geom_bar(stat = "identity", fill = "dodgerblue", color = "white") +
  scale_y_continuous(labels = scales::percent) +
  coord_flip() +
  theme_light() +
  labs(x = "", y = "Percentage of courses")
target_perc_bars
cowplot::save_plot(
  "figs/target_perc_bars.pdf",
  target_perc_bars,
  ncol = 1,
  nrow = 1
)


# Instructor background --------------------------------------------------

# Current role
table(survey_data$instructor_role)
# Affiliate Assistant Professor                       Faculty              Graduate student
#                             1                            35                             2
# well that's easy

# background in sports analytics
background_list <- c(
  "Currently or previously worked full-time in the sports industry (i.e., for a professional or collegiate team, in sports media, or for a sports data/technology vendor)",
  "Currently or previously worked part-time, interned, or consulted in the sports industry",
  "Actively publish sports analytics research",
  "Educator that uses sports datasets for class examples"
)

background_summary <- survey_data |>
  process_multi_select("instructor_background") |>
  # Fix the fact the one is broke up:
  mutate(
    choices = replace_values(
      choices,
      "Currently or previously worked part-time" ~ "Currently or previously worked part-time, interned, or consulted in the sports industry"
    )
  ) |>
  filter(
    !(choices %in% c("interned", "or consulted in the sports industry"))
  ) |>
  mutate(choices = ifelse(choices %in% background_list, choices, "Other")) |>
  # Now clean up the answers:
  mutate(
    choices = replace_values(
      choices,
      "Currently or previously worked part-time, interned, or consulted in the sports industry" ~ "Currently or previously worked part-time",
      "Currently or previously worked full-time in the sports industry (i.e., for a professional or collegiate team, in sports media, or for a sports data/technology vendor)" ~ "Currently or previously worked full-time"
    )
  ) |>
  group_by(choices) |>
  summarize(count = sum(count), .groups = "drop") |>
  mutate(pct = count / nrow(survey_data), choices = str_remove(choices, "\\."))

# # A tibble: 5 × 3
#   choices                                                                           count    pct
#   <chr>                                                                             <int>  <dbl>
# 1 Actively publish sports analytics research                                           28 0.737
# 2 Currently or previously worked full-time in the sports industry (ie., for a prof…     6 0.158
# 3 Currently or previously worked part-time, interned, or consulted in the sports i…    12 0.316
# 4 Educator that uses sports datasets for class examples                                27 0.711
# 5 Other                                                                                 2 0.0526

instr_back_perc_bars <- background_summary |>
  mutate(choices = fct_reorder(choices, pct)) |>
  ggplot(aes(x = choices, y = pct)) +
  geom_bar(stat = "identity", fill = "dodgerblue", color = "white") +
  scale_y_continuous(labels = scales::percent) +
  coord_flip() +
  theme_light() +
  labs(x = "", y = "Percentage of courses")
instr_back_perc_bars
cowplot::save_plot(
  "figs/instr_back_bars.pdf",
  instr_back_perc_bars,
  ncol = 1,
  nrow = 1
)

# Course structure and content -------------------------------------------

table(survey_data$course_purpose)
# 24 - sports analytics course focused on answering meainingful sports questions
# 9 - a statistics or data science course using sports examples to teach core methods
# 1 - A sports analytics course focused on exposing students to high level of math and stats in sports analytics and providing students an opportunity to actually produce quality work on high-level projects.
# 1 - providing Sport Management students with statistical tools they can apply in their professional careers
# 1 - An introductory course to human performance
# 1 - consulting with campus teams
# 1 - I think it’s a balance between both.  My students are learning methods that allow them to undertake cs/is PhDs

# Components (similar to prereq)
comp_list <- c(
  "Lectures",
  "Student-led projects (i.e., students originate problem scope on their own)",
  "Projects provided by instructor (i.e., instructor provides list of potential projects for students to choose from)",
  "Projects with school athletics",
  "Projects with external partners (e.g., professional sports teams/leagues, vendors)",
  "Guest talks from industry professionals",
  "Discussion-based seminars",
  "Labs (e.g., students working on in-class data analysis in R/Python)"
)

component_summary <- survey_data |>
  process_multi_select("course_components") |>
  # clean up to merge the excel together
  mutate(
    choices = ifelse(choices %in% comp_list, choices, "Other"),
    choices = replace_values(
      choices,
      "Student-led projects (i.e., students originate problem scope on their own)" ~ "Student-led projects",
      "Projects provided by instructor (i.e., instructor provides list of potential projects for students to choose from)" ~ "Projects provided by instructor",
      "Projects with external partners (e.g., professional sports teams/leagues, vendors)" ~ "Projects with external partners",
      "Labs (e.g., students working on in-class data analysis in R/Python)" ~ "Labs"
    )
  ) |>
  group_by(choices) |>
  summarize(count = sum(count), .groups = "drop") |>
  mutate(pct = count / nrow(survey_data), choices = str_remove(choices, "\\."))

# Make a bar chart for prereqs
comp_perc_bars <- component_summary |>
  filter(choices != "Other") |>
  mutate(choices = fct_reorder(choices, pct)) |>
  ggplot(aes(x = choices, y = pct)) +
  geom_bar(stat = "identity", fill = "dodgerblue", color = "white") +
  scale_y_continuous(labels = scales::percent) +
  coord_flip() +
  theme_light() +
  labs(x = "", y = "Percentage of courses")
comp_perc_bars
cowplot::save_plot(
  "figs/component_perc_bars.pdf",
  comp_perc_bars,
  ncol = 1,
  nrow = 1
)

# Learning objectives... maybe a word cloud??? Or just description summary...

# Next - topics (should also do the histogram on number of topics taught)
topic_list <- c(
  "Expected value of discrete game states",
  "Win probability",
  "(Regularized) Adjusted Plus-Minus",
  "Bradley-Terry models for pairwise comparisons",
  "Regression to the mean",
  "Linear regression",
  "Hypothesis testing",
  "Drafts",
  "Strength of schedule",
  "Elo ratings",
  "State-space models",
  "Mixed-effects or multilevel models",
  "Hierarchical Bayesian models",
  "Simulations",
  "Generalized linear models",
  "Generalized additive models",
  "Machine learning techniques",
  "Markov chains",
  "Markov decision processes",
  "Player-tracking data",
  "Pose/skeletal data",
  "Aging curves",
  "Sports betting",
  "Spatio-temporal statistics"
)

topic_summary <- survey_data |>
  mutate(
    course_topics = str_remove(
      course_topics,
      " \\(e\\.g\\., run expectancy, expected goals, expected points\\)"
    ),
    course_topics = str_remove(
      course_topics,
      " \\(e\\.g\\., draft value chart\\)"
    ),
    course_topics = str_remove(course_topics, " \\(e\\.g\\., Kalman filter\\)"),
    course_topics = str_remove(course_topics, " \\(e\\.g\\., random forests\\)")
  ) |>
  process_multi_select("course_topics")
topic_summary <- topic_summary |>
  # clean up to merge the excel together
  mutate(choices = ifelse(choices %in% topic_list, choices, "Other")) |>
  group_by(choices) |>
  summarize(count = sum(count), .groups = "drop") |>
  mutate(
    pct = count / nrow(survey_data),
    choices = str_remove(choices, "\\.")
  ) |>
  # Adding a column for type based on looking at the choices:
  mutate(
    type = c(
      "Sports",
      "Sports",
      "Sports",
      "Sports",
      "Sports",
      "Sports",
      "Stats/DS",
      "Stats/DS",
      "Stats/DS",
      "Stats/DS",
      "Stats/DS",
      "Stats/DS",
      "Stats/DS",
      "Stats/DS",
      "Stats/DS",
      "Stats/DS",
      "Sports",
      "Sports",
      "Stats/DS",
      "Stats/DS",
      "Stats/DS",
      "Sports",
      "Stats/DS",
      "Sports",
      "Sports"
    )
  )


# Make a bar chart for prereqs
topic_perc_bars <- topic_summary |>
  filter(choices != "Other") |>
  mutate(choices = fct_reorder(choices, count)) |>
  ggplot(aes(x = choices, y = pct)) +
  geom_bar(stat = "identity", color = "white", aes(fill = type)) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("darkblue", "darkorange")) +
  coord_flip() +
  theme_light() +
  theme(legend.position = "bottom") +
  labs(x = "", y = "Percentage of courses", fill = "Topic type")
topic_perc_bars
cowplot::save_plot(
  "figs/topic_perc_bars.pdf",
  topic_perc_bars,
  ncol = 1,
  nrow = 1
)


# Next the sports:
sports_list <- c(
  "Baseball",
  "Softball",
  "Basketball",
  "American Football",
  "Soccer",
  "Hockey",
  "Tennis",
  "Golf",
  "Racing",
  "Combat sports",
  "Esports",
  "Cricket",
  "Volleyball",
  "Lacrosse",
  "Field Hockey",
  "Swimming",
  "Track & Field",
  "Wrestling"
)

sports_summary <- survey_data |>
  process_multi_select("course_sports")
sports_summary <- sports_summary |>
  mutate(choices = ifelse(choices %in% sports_list, choices, "Other")) |>
  group_by(choices) |>
  summarize(count = sum(count), .groups = "drop") |>
  mutate(pct = count / nrow(survey_data), choices = str_remove(choices, "\\."))

# Make a bar chart for prereqs
sports_count_bars <- sports_summary |>
  # Remove other from the plot:
  filter(choices != "Other") |>
  mutate(choices = fct_reorder(choices, count)) |>
  ggplot(aes(x = choices, y = pct)) +
  geom_bar(stat = "identity", fill = "dodgerblue", color = "white") +
  scale_y_continuous(labels = scales::percent) +
  coord_flip() +
  theme_light() +
  labs(x = "", y = "Percentage of courses")
sports_count_bars
cowplot::save_plot(
  "figs/sports_count_bars.pdf",
  sports_count_bars,
  ncol = 1,
  nrow = 1
)

# Repeat for programming languages:

language_list <- c(
  "R",
  "Python",
  "Excel",
  "Power BI or Tableau",
  "Stan",
  "Stan",
  "PyMC",
  "Stata",
  "Minitab",
  "SAS"
)

language_summary <- survey_data |>
  process_multi_select("prog_lang") |>
  # Remove the strange students entry...
  filter(choices != "Students")
# Just use the Others here...
# language_summary <- language_summary |>
#   mutate(choices = ifelse(choices %in% language_list, choices, "Other")) |>
#   group_by(choices) |>
#   summarize(count = sum(count), .groups = "drop") |>
#   mutate(pct = count / nrow(survey_data),
#          choices = str_remove(choices, "\\."))

# Make a bar chart for language
lang_count_bars <- language_summary |>
  # Remove other from the plot:
  mutate(
    choices = fct_reorder(choices, count),
    choices = fct_relevel(choices, "none")
  ) |>
  ggplot(aes(x = choices, y = pct)) +
  geom_bar(stat = "identity", fill = "dodgerblue", color = "white") +
  scale_y_continuous(labels = scales::percent) +
  coord_flip() +
  theme_light() +
  labs(x = "", y = "Percentage of courses")
lang_count_bars
cowplot::save_plot(
  "figs/lang_count_bars.pdf",
  lang_count_bars,
  ncol = 1,
  nrow = 1
)

# Coding expectation:
coding_exp_bars <- survey_data |>
  group_by(level_coding) |>
  count() |>
  ungroup() |>
  mutate(
    level_coding = str_remove(level_coding, "(Students are expected to )"),
    level_coding = str_remove(level_coding, "(Students are )"),
    level_coding = str_remove(level_coding, "\\."),
    level_coding = fct_reorder(level_coding, n)
  ) |>
  mutate(prop = n / nrow(survey_data)) |>
  ggplot(aes(x = level_coding, y = prop)) +
  geom_bar(stat = "identity", fill = "dodgerblue", color = "white") +
  scale_y_continuous(labels = scales::percent) +
  coord_flip() +
  theme_light() +
  labs(x = "Expectation for level of coding", y = "Percentage of courses")
# Better as just reported numbers in text:
survey_data |>
  group_by(level_coding) |>
  count() |>
  mutate(prop = n / nrow(survey_data))
#   level_coding                                                                    n   prop
#   <chr>                                                                       <int>  <dbl>
# 1 Students are expected to develop code scripts to complete assignments.         24 0.632
# 2 Students are expected to develop software packages.                             1 0.0263
# 3 Students are expected to insert code into a terminal or notebook interface.     7 0.184
# 4 Students are not expected to do any coding.                                     6 0.158
# # coding_exp_bars
# cowplot::save_plot("figs/coding_exp_bars.pdf",
#                    coding_exp_bars, ncol = 1, nrow = 1)

# Make an arranged plot with both coding visualizations
cowplot::plot_grid(lang_count_bars, coding_exp_bars, ncol = 1, labels = "AUTO")

# Type of data:
survey_data |>
  group_by(type_of_data) |>
  count() |>
  View()

data_list <- c(
  "Publicly available sports data",
  "Datasets from your institution's athletic programs",
  "Proprietary datasets provided by external partners"
)

data_summary <- survey_data |>
  process_multi_select("type_of_data")
# 1 person said:
# data sets I have collected                             1 0.0263
# Will mark as other and not include in the plot
data_summary
# # A tibble: 4 × 3
#   choices                                            count    pct
#   <chr>                                              <int>  <dbl>
# 1 Publicly available sports data                        37 0.974
# 2 Datasets from your institution's athletic programs     9 0.237
# 3 Proprietary datasets provided by external partners     7 0.184
# 4 data sets I have collected                             1 0.0263
# Another one that feels fine as just in-line text

# Assessments, learning, and projects ------------------------------------

# Assessments:
assess_list <- c(
  "In-class quizzes and/or exams",
  "Take-home quizzes and/or exams",
  "Homework assignments",
  "In-class lab assignments",
  "Project",
  "Attendance / participation"
)

assess_summary <- survey_data |>
  process_multi_select("assessments")

# Make a bar chart for language
assess_count_bars <- assess_summary |>
  # Remove other from the plot:
  mutate(choices = fct_reorder(choices, count)) |>
  ggplot(aes(x = choices, y = pct)) +
  geom_bar(stat = "identity", fill = "dodgerblue", color = "white") +
  scale_y_continuous(labels = scales::percent) +
  coord_flip() +
  theme_light() +
  labs(x = "", y = "Percentage of courses")
assess_count_bars
cowplot::save_plot(
  "figs/assess_count_bars.pdf",
  assess_count_bars,
  ncol = 1,
  nrow = 1
)

# Courses with project:
table(survey_data$has_project)
#  No Yes
#   4  34
# Good - agrees with the other question!

# For projects, whats the type?
survey_data |>
  filter(has_project == "Yes") |>
  pull(project_ind_or_group) |>
  table()
#  Group projects Individual projects
#              22                   12

# Project size:
project_size_bars <- survey_data |>
  filter(has_project == "Yes", project_ind_or_group == "Group projects") |>
  group_by(project_group_size) |>
  count() |>
  mutate(prop = n / nrow(survey_data)) |>
  ggplot(aes(x = project_group_size, y = prop)) +
  geom_bar(stat = "identity", fill = "dodgerblue", color = "white") +
  scale_y_continuous(labels = scales::percent) +
  theme_light() +
  labs(
    x = "Average number of students in each project group",
    y = "Percentage of courses"
  )
project_size_bars
cowplot::save_plot(
  "figs/project_size_bars.pdf",
  project_size_bars,
  ncol = 1,
  nrow = 1
)

# None with 6 or more - not surprising

# Relationship between project size and class size:

group_project_heatmap <- survey_data |>
  mutate(
    ave_class_size = str_remove(ave_class_size, " students"),
    ave_class_size = fct_relevel(
      ave_class_size,
      "Fewer than 10",
      "10-19",
      "20-29",
      "30-49",
      "50-99",
      "100 or more"
    ),
    # Make the project size variable equal to 1 for individual:
    project_group_size = ifelse(
      !is.na(project_ind_or_group) &
        project_ind_or_group == "Individual projects",
      1,
      project_group_size
    )
  ) |>
  filter(has_project == "Yes") |>
  count(ave_class_size, project_group_size) |>
  ggplot(aes(x = ave_class_size, y = project_group_size, fill = n)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = n), color = "black", size = 4, fontface = "bold") +
  scale_fill_gradient(low = "#f7fbff", high = "darkorange", name = "Count") +
  labs(
    x = "Average number of students in class",
    y = "Average number of students in each project group"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text = element_text(size = 10),
    axis.title = element_text(size = 10),
    legend.position = "none"
  )
cowplot::save_plot(
  "figs/project_class_heatmap.pdf",
  group_project_heatmap,
  ncol = 1,
  nrow = 1
)

# Biggest challenges -----------------------------------------------------

challenge_list <- c(
  "Designing assessments that fairly evaluate student learning",
  "Finding datasets",
  "Students' varying levels of statistical or programming background",
  "Lack of existing teaching materials or textbooks",
  "Keeping course content up to date",
  "Engaging students who are primarily interested in sports but not analytics",
  "Engaging students who are primarily interested in analytics but not sports",
  "The amount of grading required",
  "Access to guest speakers",
  "Finding collaborations with athletics departments or teams",
  "Low or inconsistent student enrollment"
)

challenge_summary <- survey_data |>
  process_multi_select("challenges")
challenge_summary <- challenge_summary |>
  mutate(choices = ifelse(choices %in% challenge_list, choices, "Other")) |>
  group_by(choices) |>
  summarize(count = sum(count), .groups = "drop") |>
  mutate(pct = count / nrow(survey_data), choices = str_remove(choices, "\\."))

# Make a bar chart for prereqs
challenge_count_bars <- challenge_summary |>
  # Remove other from the plot:
  filter(choices != "Other") |>
  mutate(choices = fct_reorder(choices, count)) |>
  ggplot(aes(x = choices, y = pct)) +
  geom_bar(stat = "identity", fill = "dodgerblue", color = "white") +
  scale_y_continuous(labels = scales::percent) +
  coord_flip() +
  theme_light() +
  labs(x = "", y = "Percentage of courses")
challenge_count_bars

# Maybe with the text this is better as a table
challenge_summary |>
  # Remove other from the plot:
  filter(choices != "Other") |>
  arrange(desc(count))
#    choices                                                                    count    pct
#    <chr>                                                                      <int>  <dbl>
#  1 Students' varying levels of statistical or programming background            27 0.711
#  2 Designing assessments that fairly evaluate student learning                  19 0.5
#  3 Keeping course content up to date                                            15 0.395
#  4 Finding collaborations with athletics departments or teams                   14 0.368
#  5 Engaging students who are primarily interested in sports but not analyti…    11 0.289
#  6 Lack of existing teaching materials or textbooks                             10 0.263
#  7 The amount of grading required                                               10 0.263
#  8 Finding datasets                                                              9 0.237
#  9 Engaging students who are primarily interested in analytics but not spor…     6 0.158
# 10 Access to guest speakers                                                      5 0.132
# 11 Low or inconsistent student enrollment                                        2 0.0526

# Summary of advice... maybe just in text? dont want too many word clouds... could
# justify the Gemini summary i guess

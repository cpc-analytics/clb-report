# Community structure and membership. Requires load-data.R.
# Tag metadata is read from data/reference/community-tags.csv.
library(tidyverse)

community_tags <- read.csv(
  file.path(cfg$dir_reference, "community-tags.csv"),
  stringsAsFactors = FALSE,
  na.strings = c("", "NA")
)

community_tags <- community_tags %>%
  filter(!if_all(everything(), is.na))

type_counts <- community_tags %>%
  filter(!is.na(Tags)) %>%
  count(Type.1, sort = TRUE)

# Counts
count_of_type <- function(type) sum(type_counts$n[type_counts$Type.1 == type])
count_cop     <- count_of_type("b-CoP")
count_group   <- count_of_type("c-Group")
count_network <- count_of_type("a-Network")

# Create base dataframes
df_cop <- community_tags %>%
  filter(Type.1 == "b-CoP" & !is.na(Tags)) %>%
  select(Tags, Name, Parent_Tag)

df_group <- community_tags %>%
  filter(Type.1 == "c-Group" & !is.na(Tags)) %>%
  select(Tags, Name, Parent_Tag)

df_network <- community_tags %>%
  filter(Type.1 == "a-Network" & !is.na(Tags)) %>%
  select(Tags, Name, Parent_Tag)

# Member-tag pairs, one row per member and group tag
user_tags <- member_tags(today_members)

# Lookup for parent-child relationships. A CoP that belongs to a Network is not rolled up
# into the Network total (it is listed under it but counted on its own); groups and CoPs
# under a CoP are.
parent_lookup <- community_tags %>%
  filter(!is.na(Parent_Tag) & Parent_Tag != "") %>%
  left_join(
    community_tags %>% filter(!is.na(Tags)) %>% distinct(Tags, .keep_all = TRUE) %>%
      select(Parent_Tag = Tags, Parent_Type = Type.1),
    by = "Parent_Tag"
  ) %>%
  filter(!(Type.1 == "b-CoP" & Parent_Type %in% "a-Network")) %>%
  select(Tags, Parent_Tag)

# Add every ancestor tag for each tag a member holds. A member who holds a tag and its
# ancestor is counted once per tag.
user_tags_expanded <- expand_member_tags(user_tags, parent_lookup)

# Count unique members per tag
tag_counts <- user_tags_expanded %>%
  group_by(group_names) %>%
  summarise(Members = n_distinct(id), .groups = "drop")

# Join member counts
df_cop <- df_cop %>%
  left_join(tag_counts, by = c("Tags" = "group_names"))

df_group <- df_group %>%
  left_join(tag_counts, by = c("Tags" = "group_names"))

df_network <- df_network %>%
  left_join(tag_counts, by = c("Tags" = "group_names"))

# Replace NA with 0
df_cop$Members[is.na(df_cop$Members)] <- 0
df_group$Members[is.na(df_group$Members)] <- 0
df_network$Members[is.na(df_network$Members)] <- 0

# Sort by members
df_cop <- df_cop %>%
  arrange(desc(Members))

df_group <- df_group %>%
  arrange(desc(Members))

df_network <- df_network %>%
  arrange(desc(Members))

# Add Privacy information: Request/Join count as Open, Private/Closed as Closed
community_tags <- community_tags %>%
  rename(Privacy = Privacy..Join..Request..Private..Closed.)

add_privacy <- function(df) {
  df %>%
    left_join(
      community_tags %>% filter(!is.na(Tags)) %>% distinct(Tags, .keep_all = TRUE) %>% select(Tags, Privacy),
      by = "Tags"
    ) %>%
    mutate(
      Privacy = case_when(
        Privacy %in% c("Request", "Join") ~ "Open",
        Privacy %in% c("Private", "Closed") ~ "Closed",
        TRUE ~ Privacy
      )
    )
}

df_cop     <- add_privacy(df_cop)
df_group   <- add_privacy(df_group)
df_network <- add_privacy(df_network)

# Cross-community connection: members in two or more CoPs. Counted per top-level CoP with
# the same roll-up as the sizes table: a member of a subgroup or of a CoP nested in another
# CoP belongs to that parent CoP, and the nested CoP does not count as a separate one.
top_cop_tags <- df_cop %>%
  filter(is.na(Parent_Tag) | Parent_Tag == "" | !(Parent_Tag %in% df_cop$Tags)) %>%
  pull(Tags) %>%
  unique()
cop_counts <- cop_membership_counts(today_members$id, user_tags_expanded, top_cop_tags)
cross_community_share <- cross_community(today_members, parent_lookup, top_cop_tags)$share

cop_membership_summary <- cop_counts %>%
  mutate(Membership = case_when(
    n_cops == 0 ~ "None",
    n_cops == 1 ~ "1 CoP",
    n_cops == 2 ~ "2 CoPs",
    n_cops == 3 ~ "3 CoPs",
    TRUE        ~ "4+ CoPs"
  ),
  order = pmin(n_cops, 4)) %>%
  count(order, Membership, name = "Number of Users") %>%
  arrange(order) %>%
  mutate(`Percentage of Total Users` = fmt_pct(100 * `Number of Users` / sum(`Number of Users`))) %>%
  select(Membership, `Number of Users`, `Percentage of Total Users`)

# ---- Communities page --------------------------------------------------------

# Sizes table: each Network or top-level CoP, with its groups and CoPs indented under it. The block
# with the largest single community comes first. Columns: Display_Name, Type, Privacy, Members,
# Is_Parent.
community_sizes <- function(df_network, df_cop, df_group, community_tags) {
  display_names <- function(df, cols) {
    df %>%
      left_join(community_tags %>% select(all_of(cols)), by = "Tags") %>%
      mutate(Display_Name = if_else(is.na(Display_Name) | Display_Name == "", Name, Display_Name))
  }
  children <- display_names(bind_rows(df_group, df_cop), c("Tags", "Display_Name", "Type.1")) %>%
    filter(!is.na(Parent_Tag) & Parent_Tag != "") %>%
    select(-Tags)

  block <- function(parents, parent_type) {
    parents <- display_names(parents, c("Tags", "Display_Name")) %>% mutate(Type = parent_type)
    kids <- parents %>%
      select(Tags, Sort_Order = Members) %>%
      inner_join(children, by = c("Tags" = "Parent_Tag"), relationship = "one-to-many") %>%
      transmute(Display_Name = indent_child(Display_Name), Members, Privacy, Type = Type.1,
                Parent_Tag = Tags, Sort_Order, Is_Parent = FALSE)
    bind_rows(
      parents %>% distinct(Tags, Display_Name, Members, Privacy, Type) %>%
        transmute(Display_Name, Members, Privacy, Type, Parent_Tag = Tags,
                            Sort_Order = Members, Is_Parent = TRUE),
      kids
    ) %>%
      arrange(desc(Sort_Order), Parent_Tag, desc(Is_Parent), desc(Members))
  }
  networks <- block(df_network, "a-Network")
  cops     <- block(df_cop %>% filter(is.na(Parent_Tag) | Parent_Tag == ""), "b-CoP")
  networks_first <- max(df_network$Members, na.rm = TRUE) >= max(df_cop$Members, na.rm = TRUE)

  (if (networks_first) bind_rows(networks, cops) else bind_rows(cops, networks)) %>%
    mutate(Type = recode(Type, "a-Network" = "N", "b-CoP" = "CoP", "c-Group" = "G"),
           Display_Name = if_else(Is_Parent, bold_md(Display_Name), Display_Name))
}

# The sizes table as shown: parent rows bold, a rule above each new block
table_community_sizes <- function(sizes) {
  parent_rows <- which(sizes$Is_Parent)
  sizes %>%
    select(Display_Name, Type, Privacy, Members) %>%
    gt() %>%
    cols_label(Display_Name = "Name", Type = "Type", Privacy = "Access", Members = "Members") %>%
    cols_align(align = "left",  columns = c(Display_Name, Type, Privacy)) %>%
    cols_align(align = "right", columns = Members) %>%
    fmt_markdown(columns = Display_Name) %>%
    text_transform(locations = cells_body(columns = Privacy), fn = access_badge) %>%
    tab_style(style = cell_text(weight = "bold"), locations = cells_body(rows = parent_rows)) %>%
    tab_style(style = cell_borders(sides = "top", color = collab$fg_weakest, weight = px(1)),
              locations = cells_body(rows = parent_rows[-1])) %>%
    collab_gt_theme()
}

# The five largest CoPs (more when tied for fifth) with all-time topics, posts and likes of their
# forum category and every subcategory below it (the communities query, queries/communities.sql).
# Returns list(table, note); "n/a" where a community has no category in cfg$cop_categories.
top_cops_activity <- function(df_cop, community_tags) {
  activity_cols <- c("Topics", "Posts", "Likes")
  categories <- read_forum_query(cfg$forum_queries[["communities"]])
  top <- df_cop %>%
    distinct(Tags, .keep_all = TRUE) %>%
    slice_max(Members, n = 5, with_ties = TRUE) %>%
    arrange(desc(Members)) %>%
    left_join(community_tags %>% select(Tags, Display_Name), by = "Tags") %>%
    transmute(Tags,
              Community = if_else(is.na(Display_Name) | Display_Name == "", Name, Display_Name),
              Users = Members)
  top <- top %>%
    left_join(cop_category_activity(top$Tags, cfg$cop_categories, categories, categories), by = "Tags") %>%
    select(-Tags) %>%
    mutate(across(all_of(activity_cols), ~ ifelse(is.na(.x), "n/a", fmt_n(.x))))

  note <- "Topics, posts and likes are all-time totals for each CoP and its subgroups."
  if (any(top[activity_cols] == "n/a")) {
    note <- paste(note, "n/a: no figures for this community yet (its forum category is not set in the report settings).")
  }
  list(table = top, note = note)
}

# Cross-community map: one node per top-level CoP (sized by members), one edge per pair of CoPs
# that share members (width = members shared). Subgroup members count for their parent CoP.
community_graph <- function(user_tags_expanded, top_cop_tags, df_cop, community_tags) {
  pairs <- user_tags_expanded %>%
    filter(group_names %in% top_cop_tags) %>%
    distinct(id, group_names) %>%
    group_by(id) %>%
    filter(n() >= 2) %>%
    summarise(pair = list(combn(sort(group_names), 2, simplify = FALSE)), .groups = "drop") %>%
    unnest(pair) %>%
    mutate(from = map_chr(pair, 1), to = map_chr(pair, 2)) %>%
    count(from, to, name = "shared_members")
  sizes <- df_cop %>%
    distinct(Tags, .keep_all = TRUE) %>%
    select(name = Tags, member_count = Members)
  names <- community_tags %>% select(Tags, Display_Name) %>% distinct(Tags, .keep_all = TRUE)

  tbl_graph(edges = pairs, directed = FALSE) %>%
    activate(nodes) %>%
    left_join(sizes, by = "name") %>%
    left_join(names, by = c("name" = "Tags")) %>%
    mutate(member_count = replace_na(member_count, 1),
           display_name = if_else(is.na(Display_Name) | Display_Name == "", name, Display_Name))
}

plot_community_map <- function(graph) {
  whole_breaks <- function(x) unique(round(scales::breaks_extended(5)(x)))
  set.seed(cfg$layout_seed)  # same map on every render
  ggraph(graph, layout = "fr", niter = 3000) +
    geom_edge_link(aes(edge_width = shared_members), alpha = 0.4, color = collab$brand) +
    geom_node_point(aes(size = member_count), alpha = 0.9, color = collab$cat0) +
    geom_node_text(aes(label = display_name), repel = TRUE, size = 4, force = 10,
                   color = collab$brand_stronger, fontface = "bold") +
    # sqrt scale keeps the bubble look; breaks are whole member counts
    scale_size_continuous(range = c(3, 12), name = "Group Size", transform = "sqrt",
                          breaks = whole_breaks, labels = scales::label_number(accuracy = 1)) +
    scale_edge_width_continuous(range = c(0.5, 3), name = "Shared Members",
                                breaks = whole_breaks, labels = scales::label_number(accuracy = 1)) +
    theme_collab_map() +
    theme(plot.margin = margin(20, 20, 80, 20),  # room for the legends below
          legend.justification = "center",
          legend.box = "vertical")
}

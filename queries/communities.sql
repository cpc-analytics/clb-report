-- Data Explorer query "communities": every forum category with its parent and all-time activity,
-- counts only, no member data. Download the result into data/raw/ (the ingest script moves
-- it to data/forum-stats/). The Communities page adds up a CoP's category and every subcategory below it. The
-- category of each CoP is set in cfg$cop_categories (R/shared/config.R).
-- Columns: Category_Id, Category, Parent_Category_Id, Topics, Posts, Likes.
-- Regular, non-deleted topics and posts by members (user id above 0): no private messages or
-- moderator actions.

WITH public_posts AS (
  SELECT p.id, p.post_number, t.category_id
  FROM posts p
  JOIN topics t ON t.id = p.topic_id
  WHERE p.deleted_at IS NULL AND t.deleted_at IS NULL
    AND t.archetype = 'regular' AND p.post_type = 1 AND p.user_id > 0
),
likes AS (
  SELECT pp.category_id, count(*) AS likes
  FROM post_actions pa
  JOIN public_posts pp ON pp.id = pa.post_id
  WHERE pa.post_action_type_id = 2 AND pa.deleted_at IS NULL AND pa.user_id > 0
  GROUP BY 1
),
posts AS (
  SELECT category_id,
         count(*) FILTER (WHERE post_number = 1) AS topics,
         count(*) AS posts
  FROM public_posts
  GROUP BY 1
)
SELECT c.id                     AS "Category_Id",
       c.name                   AS "Category",
       c.parent_category_id     AS "Parent_Category_Id",
       COALESCE(p.topics, 0)    AS "Topics",
       COALESCE(p.posts, 0)     AS "Posts",
       COALESCE(l.likes, 0)     AS "Likes"
FROM categories c
LEFT JOIN posts p ON p.category_id = c.id
LEFT JOIN likes l ON l.category_id = c.id
ORDER BY c.id

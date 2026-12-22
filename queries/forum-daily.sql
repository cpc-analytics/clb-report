-- Data Explorer query "forum-daily": forum activity per day, counts only, no member data.
-- Download the result into data/raw/ (the ingest script moves it to data/forum-stats/).
-- Columns: day, measure, count. Measures:
--   signups         accounts created (system accounts excluded)
--   topics          topics created
--   posts           posts created, first posts included
--   likes           likes given
--   files_shared    files attached to posts, images excluded (screenshots are not resources)
--   resource_links  links to code and data hosts, each link counted once, on the day first posted
-- Topics, posts, likes, files and links: regular, non-deleted topics and posts by members (user
-- id above 0), no private messages or moderator actions.

WITH public_posts AS (
  SELECT p.id, p.user_id, p.post_number, p.created_at
  FROM posts p
  JOIN topics t ON t.id = p.topic_id
  WHERE p.deleted_at IS NULL AND t.deleted_at IS NULL
    AND t.archetype = 'regular' AND p.post_type = 1 AND p.user_id > 0
),
first_links AS (
  SELECT tl.url, min(tl.created_at)::date AS day
  FROM topic_links tl
  JOIN public_posts pp ON pp.id = tl.post_id
  WHERE NOT tl.internal
    AND tl.domain ILIKE ANY (ARRAY['%github.com', '%gitlab.com', '%zenodo.org', '%osf.io',
                                   '%figshare.com', '%cran.r-project.org', '%pypi.org',
                                   '%huggingface.co', '%doi.org'])
  GROUP BY tl.url
)
SELECT u.created_at::date AS day, 'signups' AS measure, count(*) AS count
FROM users u
WHERE u.id > 0 AND u.username NOT IN ('discobot', 'system')
GROUP BY 1

UNION ALL
SELECT pp.created_at::date, 'topics', count(*)
FROM public_posts pp
WHERE pp.post_number = 1
GROUP BY 1

UNION ALL
SELECT pp.created_at::date, 'posts', count(*)
FROM public_posts pp
GROUP BY 1

UNION ALL
SELECT pa.created_at::date, 'likes', count(*)
FROM post_actions pa
JOIN public_posts pp ON pp.id = pa.post_id
WHERE pa.post_action_type_id = 2 AND pa.deleted_at IS NULL AND pa.user_id > 0
GROUP BY 1

UNION ALL
SELECT up.created_at::date, 'files_shared', count(DISTINCT up.id)
FROM uploads up
JOIN upload_references ur ON ur.upload_id = up.id AND ur.target_type = 'Post'
JOIN public_posts pp ON pp.id = ur.target_id
WHERE lower(COALESCE(up.extension, '')) NOT IN ('png', 'jpg', 'jpeg', 'gif', 'webp', 'svg', 'heic', 'bmp')
GROUP BY 1

UNION ALL
SELECT fl.day, 'resource_links', count(*)
FROM first_links fl
GROUP BY 1

ORDER BY 1, 2

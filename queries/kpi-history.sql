-- Data Explorer query "kpi-history": the report's KPIs on past dates, from the forum's dated
-- tables, counts and averages only, no member data. Download the result into data/raw/
-- (the ingest script moves it to data/forum-stats/). The settings are written into the query, each followed by its
-- name in /* */, for example 90 /* active_days */. They match R/shared/config.R (tests/test-metrics.R
-- checks): change both together.
--
-- Each activity row is read once and attached to the dates whose window it falls in, so the query
-- stays within Data Explorer's time limit.
--
-- Members: accounts other than system and placeholder accounts, counted on a date if the
-- account existed then. Accounts removed since are not in the forum any more and not counted.
-- Columns: date, population, measure, key, value. Population "all", or "no_secretariat"
-- (members of the group secretariat_group left out).
--
-- Every week back from today (weeks + 1 dates), and the date window_days before today:
--   members, active (visited within active_days), posting (posted within window_days),
--   seen_active, seen_dormant, seen_uninterested, seen_unknown (last visit: within active_days,
--     within dormant_days, earlier, never),
--   engaged_high, engaged_moderate, engaged_barely (reading minutes per month, averaged over the
--     last engagement_days),
--   avg_time_read_min, avg_topics_entered, avg_posts_read, avg_likes_given, avg_topics_created,
--     avg_posts_created, avg_likes_received (per member, in the last window_days)
-- Today only:
--   retention_base (accounts at least retention_days old), retained (of those, no gap above
--     retention_gap_days between visits over the last retention_days)
-- Each quarter-end since first_year, quarter over:
--   members
-- Each quarter-end and today:
--   domain (members per e-mail domain, the domain in key)
--   groups (members per combination of groups they were in, the group names in key, comma
--     separated, automatic groups left out). Counts only: never which member is in which group.
--     Group memberships ended since are not in the forum any more and not counted.

WITH members AS (
  SELECT u.id, u.created_at::date AS created_date,
         lower(split_part(ue.email, '@', 2)) AS email_domain,
         EXISTS (SELECT 1 FROM group_users gu JOIN groups g ON g.id = gu.group_id
                 WHERE gu.user_id = u.id AND g.name = 'CollabSecretariat' /* secretariat_group */) AS secretariat
  FROM users u
  LEFT JOIN user_emails ue ON ue.user_id = u.id AND ue."primary" = true
  WHERE u.id > 0
    AND u.username NOT IN ('discobot', 'system')
    AND COALESCE(ue.email, '') NOT IN ('discobot_email', 'no_email')
),
pop AS (
  SELECT id, created_date, 'all' AS population FROM members
  UNION ALL
  SELECT id, created_date, 'no_secretariat' FROM members WHERE NOT secretariat
),
dates AS (
  SELECT (current_date - 7 * k)::date AS d FROM generate_series(0, 12 /* weeks */) AS k
  UNION
  SELECT (current_date - 30 /* window_days */)::date
),
first_d AS (SELECT min(d) AS d FROM dates),
-- activity rows from the earliest window on, one row per member and day
visits AS (
  SELECT uv.user_id, uv.visited_at AS day, uv.time_read, uv.posts_read
  FROM user_visits uv, first_d f
  WHERE uv.visited_at > f.d - 180 /* dormant_days */ AND uv.visited_at <= current_date
),
posts_d AS (
  SELECT p.user_id, p.created_at::date AS day,
         count(*) FILTER (WHERE p.post_number = 1) AS topics_created, count(*) AS posts_created
  FROM posts p
  JOIN topics t ON t.id = p.topic_id
  CROSS JOIN first_d f
  WHERE p.created_at >= f.d - 30 /* window_days */
    AND p.deleted_at IS NULL AND t.deleted_at IS NULL
    AND t.archetype = 'regular' AND p.post_type = 1 AND p.user_id > 0
  GROUP BY 1, 2
),
likes_d AS (
  SELECT pa.user_id AS giver, p.user_id AS receiver, pa.created_at::date AS day
  FROM post_actions pa
  JOIN posts p ON p.id = pa.post_id
  JOIN topics t ON t.id = p.topic_id
  CROSS JOIN first_d f
  WHERE pa.created_at >= f.d - 30 /* window_days */
    AND pa.post_action_type_id = 2 AND pa.deleted_at IS NULL AND pa.user_id > 0
    AND p.deleted_at IS NULL AND t.deleted_at IS NULL
    AND t.archetype = 'regular' AND p.post_type = 1 AND p.user_id > 0
),
views_d AS (
  SELECT tv.user_id, tv.topic_id, tv.viewed_at AS day
  FROM topic_views tv, first_d f
  WHERE tv.viewed_at > f.d - 30 /* window_days */ AND tv.viewed_at <= current_date AND tv.user_id > 0
),
-- per member and date: activity in the window before the date
v AS (
  SELECT vi.user_id AS id, dt.d,
         max(vi.day) AS last_visit,
         COALESCE(sum(vi.time_read) FILTER (WHERE vi.day > dt.d - 30 /* window_days */), 0) AS read_s,
         COALESCE(sum(vi.posts_read) FILTER (WHERE vi.day > dt.d - 30 /* window_days */), 0) AS posts_read,
         COALESCE(sum(vi.time_read) FILTER (WHERE vi.day > dt.d - 90 /* engagement_days */), 0) AS read_s_long
  FROM visits vi
  JOIN dates dt ON vi.day <= dt.d AND vi.day > dt.d - 180 /* dormant_days */
  GROUP BY 1, 2
),
pc AS (
  SELECT pd.user_id AS id, dt.d, sum(pd.topics_created) AS topics_created, sum(pd.posts_created) AS posts_created
  FROM posts_d pd
  JOIN dates dt ON pd.day <= dt.d AND pd.day > dt.d - 30 /* window_days */
  GROUP BY 1, 2
),
lg AS (
  SELECT l.giver AS id, dt.d, count(*) AS likes_given
  FROM likes_d l
  JOIN dates dt ON l.day <= dt.d AND l.day > dt.d - 30 /* window_days */
  GROUP BY 1, 2
),
lr AS (
  SELECT l.receiver AS id, dt.d, count(*) AS likes_received
  FROM likes_d l
  JOIN dates dt ON l.day <= dt.d AND l.day > dt.d - 30 /* window_days */
  GROUP BY 1, 2
),
te AS (
  SELECT vw.user_id AS id, dt.d, count(DISTINCT vw.topic_id) AS topics_entered
  FROM views_d vw
  JOIN dates dt ON vw.day <= dt.d AND vw.day > dt.d - 30 /* window_days */
  GROUP BY 1, 2
),
first_visit AS (
  SELECT user_id, min(visited_at) AS day FROM user_visits GROUP BY user_id
),
per_member AS (
  SELECT p.population, dt.d,
         CASE WHEN v.last_visit > dt.d - 90 /* active_days */  THEN 'active'
              WHEN v.last_visit > dt.d - 180 /* dormant_days */ THEN 'dormant'
              WHEN fv.day <= dt.d                               THEN 'uninterested'
              ELSE 'unknown' END AS seen,
         CASE WHEN COALESCE(v.read_s_long, 0) / 60.0 * 30 /* window_days */ / 90 /* engagement_days */
                     >= 15 /* engagement_high */ THEN 'high'
              WHEN COALESCE(v.read_s_long, 0) / 60.0 * 30 /* window_days */ / 90 /* engagement_days */
                     >= 2 /* engagement_moderate */ THEN 'moderate'
              ELSE 'barely' END AS engaged,
         COALESCE(pc.posts_created, 0) > 0 AS posted,
         COALESCE(v.read_s, 0) / 60.0       AS read_min,
         COALESCE(v.posts_read, 0)          AS posts_read,
         COALESCE(te.topics_entered, 0)     AS topics_entered,
         COALESCE(lg.likes_given, 0)        AS likes_given,
         COALESCE(pc.topics_created, 0)     AS topics_created,
         COALESCE(pc.posts_created, 0)      AS posts_created,
         COALESCE(lr.likes_received, 0)     AS likes_received
  FROM pop p
  JOIN dates dt ON p.created_date <= dt.d
  LEFT JOIN v  ON v.id  = p.id AND v.d  = dt.d
  LEFT JOIN pc ON pc.id = p.id AND pc.d = dt.d
  LEFT JOIN lg ON lg.id = p.id AND lg.d = dt.d
  LEFT JOIN lr ON lr.id = p.id AND lr.d = dt.d
  LEFT JOIN te ON te.id = p.id AND te.d = dt.d
  LEFT JOIN first_visit fv ON fv.user_id = p.id
),
weekly AS (
  SELECT population, d,
         count(*)::numeric                                      AS members,
         count(*) FILTER (WHERE seen = 'active')::numeric       AS active,
         count(*) FILTER (WHERE posted)::numeric                AS posting,
         count(*) FILTER (WHERE seen = 'active')::numeric       AS seen_active,
         count(*) FILTER (WHERE seen = 'dormant')::numeric      AS seen_dormant,
         count(*) FILTER (WHERE seen = 'uninterested')::numeric AS seen_uninterested,
         count(*) FILTER (WHERE seen = 'unknown')::numeric      AS seen_unknown,
         count(*) FILTER (WHERE engaged = 'high')::numeric      AS engaged_high,
         count(*) FILTER (WHERE engaged = 'moderate')::numeric  AS engaged_moderate,
         count(*) FILTER (WHERE engaged = 'barely')::numeric    AS engaged_barely,
         avg(read_min)        AS avg_time_read_min,
         avg(topics_entered)  AS avg_topics_entered,
         avg(posts_read)      AS avg_posts_read,
         avg(likes_given)     AS avg_likes_given,
         avg(topics_created)  AS avg_topics_created,
         avg(posts_created)   AS avg_posts_created,
         avg(likes_received)  AS avg_likes_received
  FROM per_member
  GROUP BY 1, 2
),
ret_members AS (
  SELECT id, secretariat FROM members WHERE created_date <= current_date - 365 /* retention_days */
),
ret_points AS (
  SELECT uv.user_id AS id, uv.visited_at AS day
  FROM user_visits uv
  JOIN ret_members rm ON rm.id = uv.user_id
  WHERE uv.visited_at > current_date - 365 /* retention_days */ AND uv.visited_at <= current_date
  UNION
  SELECT id, (current_date - 365 /* retention_days */)::date FROM ret_members
  UNION
  SELECT id, current_date FROM ret_members
),
ret_gaps AS (
  SELECT id, max(day - prev) AS max_gap
  FROM (SELECT id, day, lag(day) OVER (PARTITION BY id ORDER BY day) AS prev FROM ret_points) z
  GROUP BY id
),
ret AS (
  SELECT p.population,
         count(*)::numeric AS retention_base,
         count(*) FILTER (WHERE g.max_gap <= 90 /* retention_gap_days */)::numeric AS retained
  FROM ret_members rm
  JOIN ret_gaps g ON g.id = rm.id
  JOIN (SELECT 'all' AS population UNION ALL SELECT 'no_secretariat') p
    ON p.population = 'all' OR NOT rm.secretariat
  GROUP BY 1
),
quarter_ends AS (
  SELECT (q + interval '3 months' - interval '1 day')::date AS d
  FROM generate_series(make_date(2024 /* first_year */, 1, 1), current_date, interval '3 months') AS q
  WHERE (q + interval '3 months' - interval '1 day')::date < current_date
),
snap_dates AS (
  SELECT d FROM quarter_ends
  UNION
  SELECT current_date
),
member_groups AS (
  SELECT s.d, m.id, string_agg(g.name, ',' ORDER BY g.name) AS combo
  FROM snap_dates s
  JOIN members m ON m.created_date <= s.d
  JOIN group_users gu ON gu.user_id = m.id AND gu.created_at::date <= s.d
  JOIN groups g ON g.id = gu.group_id AND NOT g.automatic
  GROUP BY s.d, m.id
)
SELECT w.d AS date, w.population, x.measure, '' AS key, x.value
FROM weekly w
CROSS JOIN LATERAL (VALUES
  ('members', w.members), ('active', w.active), ('posting', w.posting),
  ('seen_active', w.seen_active), ('seen_dormant', w.seen_dormant),
  ('seen_uninterested', w.seen_uninterested), ('seen_unknown', w.seen_unknown),
  ('engaged_high', w.engaged_high), ('engaged_moderate', w.engaged_moderate),
  ('engaged_barely', w.engaged_barely),
  ('avg_time_read_min', w.avg_time_read_min), ('avg_topics_entered', w.avg_topics_entered),
  ('avg_posts_read', w.avg_posts_read), ('avg_likes_given', w.avg_likes_given),
  ('avg_topics_created', w.avg_topics_created), ('avg_posts_created', w.avg_posts_created),
  ('avg_likes_received', w.avg_likes_received)
) AS x(measure, value)

UNION ALL
SELECT current_date, r.population, x.measure, '', x.value
FROM ret r
CROSS JOIN LATERAL (VALUES ('retention_base', r.retention_base), ('retained', r.retained)) AS x(measure, value)

UNION ALL
SELECT q.d, 'all', 'members', '', count(*)::numeric
FROM quarter_ends q JOIN members m ON m.created_date <= q.d
GROUP BY q.d

UNION ALL
SELECT q.d, 'all', 'domain', m.email_domain, count(*)::numeric
FROM snap_dates q JOIN members m ON m.created_date <= q.d
WHERE COALESCE(m.email_domain, '') <> ''
GROUP BY q.d, m.email_domain

UNION ALL
SELECT mg.d, 'all', 'groups', mg.combo, count(*)::numeric
FROM member_groups mg
GROUP BY mg.d, mg.combo

ORDER BY 1, 2, 3, 4

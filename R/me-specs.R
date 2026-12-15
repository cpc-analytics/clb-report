# M&E framework: each KPI as the team defined it, in the report's house style (sentence case,
# words rather than # and %, "e-mail", the serial comma). Text only; the framework itself has the full
# context. Fields: section, short and full name, definition, source (the framework's wording) and
# source_label (the short name on the page and in the Excel), frequency,
# baseline, limitations, and `targets` (one number per year; `target` is the same in words).
me_specs <- list(
  growth = list(
    section = "Overarching", short = "Membership growth",
    name = "Membership growth trend",
    baseline = "February 2024: to find (GitHub membership numbers?)",
    targets = c(`2024` = 20, `2025` = 15, `2026` = 10, `2027` = 5, `2028` = 5, `2029` = 3, `2030` = 3),
    target = "Average growth of at least 20% per quarter in 2024, 15% in 2025, 10% in 2026, 5% in 2027 and 2028, and 3% in 2029 and 2030",
    definition = "Average growth per quarter over the last four quarters",
    source = "Forum (Discourse) only", source_label = "Discourse",
    frequency = "Quarterly"),
  engagement_overall = list(
    section = "Overarching", short = "Engagement and reach",
    name = "Engagement and reach",
    baseline = "0 (February 2024)",
    target = "Not set",
    definition = "To be defined",
    source = "In progress: to be drawn from across platforms. So far WordPress (Koko Analytics), GitHub and events",
    source_label = "GitHub, WordPress, events (more to define)",
    frequency = "Quarterly"),
  institutions = list(
    section = "Overarching", short = "Institutions",
    name = "Number of different institutions",
    baseline = "0 (February 2024)",
    targets = c(`2024` = 25, `2025` = 50, `2026` = 450, `2027` = 500, `2028` = 525, `2029` = 550, `2030` = 550),
    target = "25 in 2024, 50 in 2025, 450 in 2026, 500 in 2027, 525 in 2028, and 550 in 2029 and 2030",
    definition = "Number of distinct e-mail domains affiliated to known institutions, from the list of e-mail domains of all members",
    source = "Forum (Discourse) only: membership list", source_label = "Discourse",
    frequency = "Quarterly",
    limitations = "Some people sign up with an e-mail that is not affiliated to an institution (such as Gmail or Yahoo)."),
  regions = list(
    section = "Overarching", short = "Regional distribution",
    name = "Membership distribution by region",
    baseline = "0 (February 2024)",
    targets = c(`2026` = 10, `2027` = 10, `2028` = 10, `2029` = 10, `2030` = 10),
    target = "No region below 10% of members, every year from 2026 to 2030",
    definition = "Share of members in each WHO region, among members whose country is known (to confirm)",
    source = "Forum (Discourse) only: quarterly pull of IP addresses (interim; goal: member management system)", source_label = "Discourse",
    frequency = "Quarterly",
    limitations = "It shows where members log in from, not necessarily where they are based."),
  nps = list(
    section = "Connection", short = "Net Promoter Score",
    name = "Net Promoter Score",
    objective = "Connect a global analytics network",

    baseline = "0 (February 2024)",
    targets = c(`2024` = 8, `2025` = 8, `2026` = 8, `2027` = 8, `2028` = 8, `2029` = 8, `2030` = 8),
    target = "8 or more every year from 2024 to 2030",
    definition = "Net Promoter Score (NPS), a customer loyalty metric: the percentage of promoters (ratings of 9 or 10) minus the percentage of detractors (ratings of 0 to 6), giving a score from \u2212100 to +100",
    source = "Survey", source_label = "Survey",
    frequency = "Twice a year",
    limitations = "The survey mainly reaches Discourse members, and the results may be biased towards those who choose to respond."),
  find_collaborators = list(
    section = "Connection", short = "Found collaborators",
    name = "Percentage of surveyed members reporting they were able to find collaborators",
    objective = "Connect a global analytics network",

    baseline = "To decide: February 2024 or the first survey (2026 H2)",
    targets = c(`2026` = 40, `2027` = 30, `2028` = 20, `2029` = 15, `2030` = 15),
    target = "Not measured in 2024 or 2025; 40% in 2026, 30% in 2027, 20% in 2028, and 15% in 2029 and 2030",
    definition = "Number of survey respondents answering Yes to \u201cHave you been able to find people to collaborate with through Collaboratory?\u201d, divided by the total number of survey respondents",
    source = "Survey", source_label = "Survey",
    frequency = "Twice a year",
    limitations = "The survey mainly reaches Discourse members, and the results may be biased towards those who choose to respond."),
  # Collaboration (framework of 3 Dec 2026): one panel per output, in the framework's order
  resources_shared = list(
    section = "Collaboration", short = "Resources shared",
    name = "Number of resources, tools, or knowledge assets shared or uploaded",
    objective = "Enable collaborative analysis",

    baseline = "To find: can we tell what the mpox community was sharing?",
    targets = c(`2024` = 10, `2025` = 50, `2026` = 100, `2027` = 100),
    target = "10 in 2024, 50 in 2025, and 100 in 2026 and 2027; from 2028 the indicator will be updated with the launch of the Collaboratory Commons",
    definition = "Files shared on Discourse, and links and files shared on GitHub (which ones: to be defined); on grEPI, packages counted by disease",
    source = "Count across Collaboratory Discourse, affiliated GitHub repositories, and grEPI. So far forum (Discourse) only: files attached to posts and links to code and data hosts", source_label = "Discourse",
    frequency = "Quarterly",
    limitations = "To be defined."),
  tools_applied = list(
    section = "Collaboration", short = "Tools adapted and applied",
    name = "Models, tools, workflows, and analytical approaches adapted and applied across settings",
    objective = "Enable collaborative analysis",

    baseline = "To be defined", target = "Not set",
    definition = "To be defined with the Collaboratory Commons",
    source = "To be defined with the Collaboratory Commons", source_label = "To be defined with the Commons"),
  uptime = list(
    section = "Collaboration", short = "Platform uptime",
    name = "Platform uptime: share of time Collaboratory stays operational and accessible without interruption",
    objective = "Enable collaborative analysis",

    baseline = "To be defined", target = "Not set",
    definition = "The percentage of time a platform, system, or online service remains available and functioning correctly per year: (total time \u2212 downtime) \u00f7 total time \u00d7 100",
    source = "To be defined", source_label = "To be defined"),
  multi_community = list(
    section = "Collaboration", short = "Members in 2+ communities",
    name = "Percentage of members affiliated with more than one community",
    objective = "Enable collaborative analysis",

    baseline = "0 (February 2024)",
    targets = c(`2026` = 10, `2027` = 11, `2028` = 12, `2029` = 13, `2030` = 14),
    target = "2024 and 2025: values to get (no target); 10% in 2026, 11% in 2027, 12% in 2028, 13% in 2029, and 14% in 2030",
    definition = "Members of Collaboratory's Discourse platform who belong to more than one community of practice",
    source = "Forum (Discourse) only", source_label = "Discourse",
    frequency = "Quarterly",
    limitations = "Not every member will want to take part in several communities: some will join one for a specific area of work, and some will be in no community."),
  # Analytical Impact (framework of 3 Dec 2026): one panel per indicator, in the framework's order
  knowledge_resources = list(
    section = "Analytical Impact", short = "Knowledge resources",
    name = "Number of knowledge resources, guides, or frameworks developed, curated, or updated",
    objective = "Optimize analytics for impact",

    baseline = "To get from historical references", target = "Not set",
    definition = "Count of materials created or updated by the Secretariat to facilitate collaborative analytics on Collaboratory (for example guides, onboarding materials, and frameworks)",
    source = "Collaboratory ecosystem", source_label = "Collaboratory ecosystem",
    frequency = "Twice a year",
    limitations = "This excludes tools and large initiatives, focusing on individual resources. The definition is complex, so the items counted will be listed for cross-checking and clarity."),
  mobilization_time = list(
    section = "Analytical Impact", short = "Mobilization time",
    name = "Mobilization time: time to stand up an analytical response community when a PHEIC is declared",
    objective = "Optimize analytics for impact",

    baseline = "0 (February 2024)",
    targets = c(`2026` = 5, `2027` = 4, `2028` = 3, `2029` = 2, `2030` = 2),
    target = "Not measured in 2024 or 2025; 5 days or fewer in 2026, 4 in 2027, 3 in 2028, and 2 in 2029 and 2030",
    definition = "Days between a PHEIC announcement and the launch of an outbreak-specific community of practice on Discourse (or the re-activation of previous activities)",
    source = "WHO website; Discourse", source_label = "WHO website, Discourse",
    frequency = "Per incident",
    limitations = "The indicator is triggered only when a PHEIC is declared, and none may be declared in a reporting period."),
  analytical_requests = list(
    section = "Analytical Impact", short = "Analytical requests",
    name = "Number of analytical requests facilitated by the Secretariat",
    objective = "Optimize analytics for impact",

    baseline = "0 (February 2024); 2024 numbers to get", target = "Not set",
    definition = "Number of times Collaboratory receives and completes a request for support in performing an analysis or for connections to experts. Completion means facilitating the introduction or connection (definition to be reviewed).",
    source = "Interim: e-mails received by the team and the Collaboratory inbox. Goal: an analytical request mechanism",
    source_label = "E-mails (interim)",
    frequency = "Quarterly",
    limitations = "When possible, Collaboratory will follow up to find out the outcome of an introduction, but those outcomes are outside Collaboratory's influence."),
  policy_impact_survey = list(
    section = "Analytical Impact", short = "Policy or response impact",
    name = "Percentage of surveyed members reporting contribution to policy or response impact",
    objective = "Optimize analytics for impact",

    baseline = "To decide: February 2024 or the first survey (2026 H2)",
    targets = c(`2026` = 40, `2027` = 45, `2028` = 50, `2029` = 55, `2030` = 55),
    target = "Not measured in 2024 or 2025; 40% in 2026, 45% in 2027, 50% in 2028, and 55% in 2029 and 2030",
    definition = "Number of survey respondents answering Yes to \u201cDoes participation in Collaboratory influence how you work to have more policy and response impact?\u201d, divided by the total number of survey respondents",
    source = "Survey", source_label = "Survey",
    frequency = "Twice a year",
    limitations = "The survey mainly reaches Discourse members, and the results may be biased towards those who choose to respond."),
  demonstrated_impact = list(
    section = "Analytical Impact", short = "Demonstrated impact",
    name = "Demonstrated policy or response impact",
    objective = "Optimize analytics for impact",

    baseline = "0 (February 2024)",
    targets = c(`2024` = 1, `2025` = 1, `2026` = 1, `2027` = 2, `2028` = 2, `2029` = 2, `2030` = 2),
    target = "1 a year in 2024, 2025, and 2026; 2 a year from 2027 to 2030",
    definition = "Documented instances in which analytical work conducted through and enabled by Collaboratory contributed to public health impact, for example public health policy, outbreak response decisions, or analytical capacity, processes, and outputs",
    source = "Case studies", source_label = "Case studies",
    frequency = "Annually"),
  time_to_insight = list(
    section = "Analytical Impact", short = "Time to insight",
    name = "Self-reported reduction in effort or time to insight",
    objective = "Optimize analytics for impact",

    baseline = "To decide: February 2024 or the first survey (2026 H2)",
    targets = c(`2026` = 60, `2027` = 65, `2028` = 70, `2029` = 70, `2030` = 70),
    target = "Not measured in 2024 or 2025; 60% in 2026, 65% in 2027, and 70% from 2028 to 2030",
    definition = "Percentage of survey respondents reporting at least one of: Found something, Avoiding duplicated work, Reused/built on existing tools/analysis, or Time savings",
    source = "Survey", source_label = "Survey",
    frequency = "Twice a year",
    limitations = "The survey mainly reaches Discourse members, and the results may be biased towards those who choose to respond.")
)

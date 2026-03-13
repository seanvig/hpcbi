## Script to generate the mock SQLite database for demo deployment.
## Run this script to regenerate inst/extdata/mock.db
##
## Usage: source("data-raw/create_mock_db.R")

library(DBI)
library(RSQLite)

set.seed(42)

out_path <- here::here("inst", "extdata", "mock.db")
if (file.exists(out_path)) file.remove(out_path)
con <- dbConnect(SQLite(), out_path)

# ── users ──────────────────────────────────────────────────────────────────────

users <- data.frame(
  user_code = c("abrow", "cchen", "ddiaz", "efink", "ggupta",
                "hhill", "ijone", "jkim",  "klope", "lmart",
                "mnaka", "norto", "opete", "pquin", "rross"),
  username  = c("abrown", "cchen", "ddiaz", "efink", "ggupta",
                "hhill", "ijones", "jkim", "kloper", "lmartin",
                "mnakamura", "norton", "opeter", "pquinn", "rross"),
  user_email = c(
    "alice.brown@childrens.org", "charles.chen@childrens.org",
    "diana.diaz@childrens.org",  "evan.fink@childrens.org",
    "gita.gupta@childrens.org",  "henry.hill@childrens.org",
    "iris.jones@childrens.org",  "james.kim@childrens.org",
    "karla.loper@childrens.org", "luis.martin@childrens.org",
    "mia.nakamura@childrens.org","neil.norton@childrens.org",
    "omar.peter@childrens.org",  "paula.quinn@childrens.org",
    "raj.ross@childrens.org"
  ),
  department = c(
    "Bioinformatics", "Genomics", "Bioinformatics", "Computational Biology",
    "Genomics", "Pediatrics Research", "Bioinformatics", "Genomics",
    "Computational Biology", "Pediatrics Research", "Bioinformatics",
    "Genomics", "Pediatrics Research", "Computational Biology", "Genomics"
  ),
  job_title = c(
    "Senior Bioinformatician", "Research Scientist", "Bioinformatician",
    "Data Scientist", "Postdoctoral Researcher", "Research Associate",
    "Staff Scientist", "Graduate Student", "Data Analyst",
    "Research Associate", "Bioinformatician", "Research Scientist",
    "Clinical Data Analyst", "Computational Biologist", "Postdoctoral Researcher"
  ),
  stringsAsFactors = FALSE
)

dbWriteTable(con, "users", users, overwrite = TRUE)

# ── lan ────────────────────────────────────────────────────────────────────────

lan <- data.frame(
  lan_code         = c("BINFO01", "GENOM02", "PEDS03", "COMP04", "MULTI05"),
  lan              = c("Bioinformatics Core", "Genomics Lab", "Pediatrics Research",
                       "Computational Biology", "Multi-PI Collaboration"),
  accounting_unit  = c("AU-BINFO", "AU-GENOM", "AU-PEDS", "AU-COMP", "AU-MULTI"),
  owner_email      = c("alice.brown@childrens.org",  "charles.chen@childrens.org",
                       "henry.hill@childrens.org",   "karla.loper@childrens.org",
                       "gita.gupta@childrens.org"),
  pi_email_or_group_id = c(
    "alice.brown@childrens.org", "charles.chen@childrens.org",
    "henry.hill@childrens.org",  "karla.loper@childrens.org",
    "gita.gupta@childrens.org"
  ),
  expiration_date  = rep("2026-12-31", 5),
  lan_validated_yn = rep("Y", 5),
  stringsAsFactors = FALSE
)

dbWriteTable(con, "lan", lan, overwrite = TRUE)

# ── project ────────────────────────────────────────────────────────────────────

project <- data.frame(
  project_code = c("PROJ-PCG", "PROJ-SCA", "PROJ-CVC", "PROJ-EPI",
                   "PROJ-IMM", "PROJ-NEU", "PROJ-MET", "PROJ-RNA"),
  project_name = c(
    "Pediatric Cancer Genomics", "Single-Cell Atlas",
    "Clinical Variant Calling",  "Epigenomics Initiative",
    "Immunology Profiling",      "Neurodevelopment Study",
    "Metabolomics Pipeline",     "RNA Structure Analysis"
  ),
  project_created_datetm = rep("2020-01-15 08:00:00", 8),
  project_updated_datetm = rep("2024-06-01 12:00:00", 8),
  stringsAsFactors = FALSE
)

dbWriteTable(con, "project", project, overwrite = TRUE)

# ── project_lan ────────────────────────────────────────────────────────────────

project_lan <- data.frame(
  project_code         = c("PROJ-PCG", "PROJ-PCG", "PROJ-SCA", "PROJ-CVC",
                           "PROJ-EPI", "PROJ-IMM", "PROJ-IMM", "PROJ-NEU",
                           "PROJ-MET", "PROJ-RNA", "PROJ-RNA", "PROJ-EPI"),
  lan_code             = c("BINFO01", "GENOM02", "GENOM02", "BINFO01",
                           "COMP04",  "PEDS03",  "BINFO01", "PEDS03",
                           "COMP04",  "BINFO01", "MULTI05", "MULTI05"),
  effective_start_date = rep("2020-01-01", 12),
  effective_end_date   = rep("2026-12-31", 12),
  create_datetm        = rep("2020-01-15 08:00:00", 12),
  update_datetm        = rep("2024-06-01 12:00:00", 12),
  stringsAsFactors = FALSE
)

dbWriteTable(con, "project_lan", project_lan, overwrite = TRUE)

# ── project_user ───────────────────────────────────────────────────────────────

project_user <- data.frame(
  user_code    = c("abrow","abrow","cchen","cchen","ddiaz","efink","ggupta","ggupta",
                   "hhill","ijone","jkim","klope","lmart","mnaka","norto",
                   "opete","pquin","rross","rross","mnaka"),
  project_code = c("PROJ-PCG","PROJ-RNA","PROJ-SCA","PROJ-CVC","PROJ-PCG",
                   "PROJ-EPI","PROJ-IMM","PROJ-PCG","PROJ-NEU","PROJ-PCG",
                   "PROJ-SCA","PROJ-MET","PROJ-NEU","PROJ-RNA","PROJ-SCA",
                   "PROJ-IMM","PROJ-EPI","PROJ-CVC","PROJ-MET","PROJ-EPI"),
  expiration_date = rep("2026-12-31", 20),
  create_datetm   = rep("2020-03-01 09:00:00", 20),
  stringsAsFactors = FALSE
)

dbWriteTable(con, "project_user", project_user, overwrite = TRUE)

# ── hpc_log ────────────────────────────────────────────────────────────────────

n <- 8000

queues   <- c("small_jobs.q", "long_jobs.q", "largemem.q", "gpu.q", "short.q")
q_weight <- c(0.40, 0.20, 0.15, 0.10, 0.15)

# Assign each user to their primary project via project_user
user_project_map <- setNames(project_user$project_code,
                             project_user$user_code)
# For users with multiple projects, pick the first assignment
user_project_map <- user_project_map[!duplicated(names(user_project_map))]

# Assign each project to a LAN via project_lan (first match)
proj_lan_map <- setNames(project_lan$lan_code,
                         project_lan$project_code)
proj_lan_map <- proj_lan_map[!duplicated(names(proj_lan_map))]

sampled_users   <- sample(users$username, n, replace = TRUE,
                          prob = c(0.12, 0.10, 0.08, 0.07, 0.07,
                                   0.06, 0.08, 0.09, 0.07, 0.06,
                                   0.05, 0.05, 0.04, 0.04, 0.02))
sampled_ucodes  <- users$user_code[match(sampled_users, users$username)]
sampled_projs   <- user_project_map[sampled_ucodes]
sampled_lans    <- proj_lan_map[sampled_projs]

sampled_queues  <- sample(queues, n, replace = TRUE, prob = q_weight)

# End datetm: spread evenly over 2021-01-01 to 2024-12-31
start_epoch <- as.numeric(as.POSIXct("2021-01-01 00:00:00", tz = "UTC"))
end_epoch   <- as.numeric(as.POSIXct("2024-12-31 23:59:59", tz = "UTC"))
end_epochs  <- sort(sample(seq(start_epoch, end_epoch, by = 60), n))

duration_min <- round(pmax(5, rlnorm(n, meanlog = 4.5, sdlog = 1.8)))
start_epochs <- end_epochs - duration_min * 60
queue_wait   <- round(pmax(1, rlnorm(n, meanlog = 3, sdlog = 1.2)))
queue_epochs <- start_epochs - queue_wait * 60

format_dt <- function(ep) format(as.POSIXct(ep, tz = "UTC", origin = "1970-01-01"),
                                  "%Y-%m-%d %H:%M:%S")

ncpus_by_q <- list(
  "small_jobs.q" = function(n) sample(1:8,  n, replace = TRUE),
  "long_jobs.q"  = function(n) sample(1:16, n, replace = TRUE),
  "largemem.q"   = function(n) sample(4:32, n, replace = TRUE),
  "gpu.q"        = function(n) sample(1:4,  n, replace = TRUE),
  "short.q"      = function(n) sample(1:4,  n, replace = TRUE)
)
ncpus <- mapply(function(q) ncpus_by_q[[q]](1), sampled_queues)

ngpus <- ifelse(sampled_queues == "gpu.q",
                sample(1:4, n, replace = TRUE), 0L)

mem_req <- round(pmax(1, rlnorm(n, meanlog = 3.0, sdlog = 1.0)), 2)
# largemem gets bigger allocations
mem_req[sampled_queues == "largemem.q"] <-
  round(pmax(16, rlnorm(sum(sampled_queues == "largemem.q"), meanlog = 5, sdlog = 0.8)), 2)

peak_mem  <- round(pmin(mem_req, mem_req * runif(n, 0.4, 1.0)), 2)
avg_mem   <- round(pmin(peak_mem, peak_mem * runif(n, 0.3, 0.9)), 2)
peak_cpu  <- round(runif(n, 10, 100), 1)

units <- round(ncpus * duration_min / 60, 4)

exit_codes <- sample(c(0L, 1L, 137L, 143L),
                     n, replace = TRUE, prob = c(0.90, 0.05, 0.03, 0.02))

hpc_log <- data.frame(
  event_jobid   = paste0(seq_len(n), ".0"),
  event_type    = "E",
  jobname       = paste0("job_", seq_len(n)),
  queue         = sampled_queues,
  user_name     = sampled_users,
  exit_status   = exit_codes,
  start_datetm  = format_dt(start_epochs),
  end_datetm    = format_dt(end_epochs),
  queue_datetm  = format_dt(queue_epochs),
  units         = units,
  project_code  = sampled_projs,
  account       = sampled_lans,
  memory_gb     = mem_req,
  peak_memory_gb = peak_mem,
  avg_memory_gb  = avg_mem,
  ncpus         = as.integer(ncpus),
  ngpus         = as.integer(ngpus),
  peak_cpu_pct  = peak_cpu,
  duration_min  = as.integer(duration_min),
  stringsAsFactors = FALSE
)

dbWriteTable(con, "hpc_log", hpc_log, overwrite = TRUE)

dbDisconnect(con)
message("Mock database written to: ", out_path)
message("Rows written:")
message("  hpc_log:      ", nrow(hpc_log))
message("  users:        ", nrow(users))
message("  project:      ", nrow(project))
message("  lan:          ", nrow(lan))
message("  project_lan:  ", nrow(project_lan))
message("  project_user: ", nrow(project_user))

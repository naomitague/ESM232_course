# =====================================================================
# Share course materials with students
#
# Copies released materials to the student repository and pushes them.
# The download button on the website always gives the latest version.
#
#   Rscript share_with_students.R
#       share every lecture, discussion and assignment that is released,
#       (no "# " in front of it in the render list of _quarto.yml).
#       Students get both the full lecture, for taking notes, and its
#       scaffold. Run this before class, after releasing the lecture.
#
#   Rscript share_with_students.R lecture7_sensitivity
#       optional: also share ONLY THE SCAFFOLD of a lecture that isn't
#       released yet (you can list more than one)
#
#   Rscript share_with_students.R --check
#       show what would change, without changing the student repository
#
# It finds the R functions, data, images and papers that each file uses.
# HTML comments and speaker notes (::: notes) are left out of the copies.
# It asks before pushing, and never deletes anything from the student repo.
# Edit files here, not in the student repository.
# =====================================================================

student_url <- "https://github.com/naomitague/EDS-230-ESM-232-W27.git"

# local copy of the student repository: next to this folder, not inside it
student_dir <- Sys.getenv("STUDENT_DIR", "../EDS-230-ESM-232-W27")

# extra files to share that the lectures don't mention, e.g. "papers/mypaper.pdf"
always_share <- c()

# ---------------------------------------------------------------------

if (!file.exists("_quarto.yml") || !dir.exists("student_repo")) {
  stop("Run this from the main course folder (the one with _quarto.yml)")
}

args <- commandArgs(trailingOnly = TRUE)
check_only <- "--check" %in% args
early <- setdiff(args, "--check")
if (any(startsWith(early, "-"))) stop("Unknown option: ", early[startsWith(early, "-")][1])

git <- function(..., capture = FALSE) {
  out <- suppressWarnings(system2("git", c("-C", shQuote(student_dir), ...),
                                  stdout = if (capture) TRUE else "", stderr = if (capture) TRUE else ""))
  status <- if (capture) attr(out, "status") else out
  if (!is.null(status) && status != 0) stop("git ", paste(..., collapse = " "), " failed\n", if (capture) paste(out, collapse = "\n"))
  if (capture) out else invisible(out)
}

read_text <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

matches <- function(pattern, text) {
  m <- regmatches(text, gregexpr(pattern, text, perl = TRUE))[[1]]
  sub(pattern, "\\1", m, perl = TRUE)
}

# remove notes that are only for the instructor
strip_notes <- function(text) {
  text <- gsub("(?s)```\\{=html\\}\\s*<!--.*?-->\\s*```\\n*", "", text, perl = TRUE)
  text <- gsub("(?s)<!--.*?-->\\n*", "", text, perl = TRUE)
  gsub("(?sm)^:{3,} *(notes|\\{\\.notes\\}) *\\n.*?^:{3,} *$\\n*", "", text, perl = TRUE)
}

# files that a .qmd or .R file uses
uses <- function(f) {
  text <- read_text(f)
  if (grepl("\\.qmd$", f)) text <- strip_notes(text)
  root <- matches("[\"'](?:\\.\\./)?((?:R|Data|lectures_qmd/img)/[^\"']+)[\"']", text)
  if (!grepl("\\.qmd$", f)) return(root)
  # links, images and css are written relative to the file
  rel <- c(matches("\\]\\(<?([^)>\\s]+)", text), matches("src=[\"']([^\"']+)[\"']", text))
  css <- matches("(?m)^css: *(.*)$", text)
  rel <- c(rel, if (length(css)) matches("([A-Za-z0-9_./-]+\\.css)", paste(css, collapse = " ")))
  rel <- rel[!grepl("^(https?:|mailto:|#|data:)", rel)]
  rel <- vapply(sub("#.*$", "", rel), utils::URLdecode, "", USE.NAMES = FALSE)
  c(root, file.path(dirname(f), rel))
}

tidy_path <- function(p) {
  p <- gsub("/+", "/", p)
  while (any(grepl("[^/.]+/\\.\\./", p))) p <- sub("[^/]+/\\.\\./", "", p)
  sub("^\\./", "", p)
}

# ---- 1. which pages are released? ------------------------------------

yml <- readLines("_quarto.yml", warn = FALSE)
start <- grep("^  render:", yml)[1]
end <- grep("^  resources:", yml)[1]
pages <- grep("^ +- ", yml[start:end], value = TRUE)
pages <- gsub("^ +- +|[\"']| +$", "", pages)
pages <- pages[grepl("^(lectures_qmd|DiscussionSections|assignments)/.*\\.qmd$", pages)]

scaffolds <- sub("\\.qmd$", "_scaffold.qmd", pages)
share <- c(pages, scaffolds[file.exists(scaffolds)])

for (e in early) {
  f <- file.path("lectures_qmd", paste0(sub("(_scaffold)?(\\.qmd)?$", "", basename(e)), "_scaffold.qmd"))
  if (!file.exists(f)) stop("There is no scaffold called ", f)
  share <- c(share, f)
}
share <- unique(share)
missing_pages <- share[!file.exists(share)]
if (length(missing_pages)) stop("Not found: ", paste(missing_pages, collapse = ", "))

# ---- 2. add everything those pages use -------------------------------

files <- share
queue <- share
not_found <- character()
not_released <- character()
while (length(queue)) {
  f <- queue[1]
  queue <- queue[-1]
  for (u in unique(tidy_path(uses(f)))) {
    if (u %in% files) next
    if (grepl("^(lectures_qmd|DiscussionSections|assignments)/.*\\.(qmd|html)$", u)) {
      if (!sub("\\.html$", ".qmd", u) %in% files) not_released <- c(not_released, paste0(u, "  (linked from ", f, ")"))
    } else if (file.exists(u) && !dir.exists(u) && !startsWith(u, "..")) {
      files <- c(files, u)
      if (grepl("\\.R$", u)) queue <- c(queue, u)
    } else if (!dir.exists(u)) {
      not_found <- c(not_found, paste0(u, "  (used in ", f, ")"))
    }
  }
}
files <- unique(c(files, always_share))

# ---- 3. update the local copy of the student repository ---------------

if (!dir.exists(file.path(student_dir, ".git"))) {
  message("Making a local copy of the student repository in ", student_dir)
  if (system2("git", c("clone", "-q", student_url, shQuote(student_dir))) != 0) stop("Could not clone ", student_url)
}
if (length(git("status", "--porcelain", capture = TRUE))) {
  stop("There are changes in ", student_dir, " that this script didn't make (or a run that stopped part way).\n",
       "Look at them first: commit the ones you want to keep, or undo them, then run this again.")
}
git("pull", "-q", "--ff-only")

copy_all <- function(to) {
  for (f in files) {
    dir.create(file.path(to, dirname(f)), recursive = TRUE, showWarnings = FALSE)
    if (grepl("\\.qmd$", f)) {
      writeLines(strip_notes(read_text(f)), file.path(to, f), useBytes = TRUE)
    } else {
      file.copy(f, file.path(to, f), overwrite = TRUE)
    }
  }
  file.copy("student_repo/README.md", file.path(to, "README.md"), overwrite = TRUE)
  file.copy("student_repo/gitignore.txt", file.path(to, ".gitignore"), overwrite = TRUE)
  # marks the top folder, so that here() works in the zip file too
  rproj <- grep("^BuildType", readLines("ESM232_course.Rproj"), value = TRUE, invert = TRUE)
  writeLines(rproj, file.path(to, "EDS-230-ESM-232-W27.Rproj"))
}

undo <- function() {
  git("reset", "-q", "--hard")
  invisible()
}

copy_all(student_dir)
git("add", "-A")
changes <- git("-c", "core.quotepath=false", "diff", "--cached", "--name-status", capture = TRUE)

# ---- 4. report, and ask before pushing --------------------------------

cat("\nReleased pages and scaffolds:\n", paste0("  ", share, "\n"), sep = "")
if (length(not_released)) cat("\nLinks to pages that aren't released yet (not copied):\n", paste0("  ", unique(not_released), "\n"), sep = "")
if (length(not_found)) cat("\nWARNING - used, but not found in this folder:\n", paste0("  ", unique(not_found), "\n"), sep = "")

if (!length(changes)) {
  # finish a push that failed last time (for example, no internet)
  if (!check_only && length(git("log", "--oneline", "@{u}..HEAD", capture = TRUE))) git("push", "-q")
  cat("\nThe student repository is already up to date.\n")
  quit(save = "no")
}
cat("\nChanges for students (A = new, M = updated):\n", paste0("  ", changes, "\n"), sep = "")

if (check_only) {
  undo()
  cat("\nCheck only: nothing was shared.\n")
  quit(save = "no")
}

cat("\nShare these with students now? (y/n) ")
answer <- readLines(file("stdin"), n = 1)
if (!length(answer) || !tolower(trimws(answer)) %in% c("y", "yes")) {
  undo()
  cat("OK, nothing was shared.\n")
  quit(save = "no")
}
git("commit", "-q", "-m", shQuote(paste("Course materials,", format(Sys.Date(), "%B %d, %Y"))))
git("push", "-q")
cat("Done. Students can pull, or use the download button on the website.\n")

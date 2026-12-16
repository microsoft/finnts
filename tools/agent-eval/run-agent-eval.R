# Dev-only live Agent eval: compares Agent forecast searches on two versions of finnts with a real
# LLM. Usage and safety notes are in README.md next to this file. Run it with Rscript:
#   Rscript tools/agent-eval/run-agent-eval.R [--self-test | --run] [options]
local({
  file_arg <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE))
  if (length(file_arg) != 1) {
    stop("Run this script with Rscript: Rscript tools/agent-eval/run-agent-eval.R [options]", call. = FALSE)
  }
  script <- normalizePath(file_arg, winslash = "/", mustWork = TRUE)
  sys.source(file.path(dirname(script), "agent-eval.R"), envir = environment())
  status <- agent_eval_main(commandArgs(trailingOnly = TRUE), script)
  quit(save = "no", status = status)
})

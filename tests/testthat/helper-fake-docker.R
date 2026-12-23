## Fake `docker`, `dotnet` and `rsync` executables for the run-path tests.
##
## The run helpers call these tools by name (processx, system2), so a stub earlier on `PATH` reaches
## the real code -- argument building, polling loops, exit-code handling -- without Docker, LANDIS-II
## or a network share. Each stub is a POSIX sh script written to a per-test temp dir, which is also
## where it keeps its state and appends one line per call (`<tool>_calls.log`).
##
## Behaviour is set through environment variables, scoped to the test by `local_fake_bin()`:
##   FAKE_DOCKER_MODE       `docker run --entrypoint dotnet`: complete, fail (exit 3), conflict (name
##                          in use, exit 125), hang (logs completion, then waits for `docker stop` and
##                          exits 143), or an FPSM mode: fps_ok, fps_benign, fps_serious,
##                          fps_nooutput, fps_fail (exit 2).
##   FAKE_DOCKER_POOL_MODE  `docker run -d`: ok, conflict, fail.
##   FAKE_RSYNC_RC          exit status of `rsync`; 0 copies the source into the destination.
##   The three take a comma-separated list, one entry per call; the last entry repeats.
##   FAKE_LANDIS_VERSION    version in the console banner (default 8.0); "none" prints no banner.
##   FAKE_DOCKER_PULL_RC    exit status of `docker pull` (default 0).
##   FAKE_DOCKER_DIGEST     what `docker image inspect` prints; "none" makes it fail.
##   FAKE_DOCKER_STATS      what `docker stats` prints (default 1.5GiB / 10GiB).
##   FAKE_DOCKER_EXEC_RC    exit status of `docker exec` (default 0).
##   FAKE_RUN_SEC           seconds a completing run (docker or dotnet) stays alive after logging.
##   FAKE_START_SEC         seconds a completing docker run waits before logging (default 0).
##   FAKE_DOTNET_RC         exit status of a `dotnet <console> <scenario>` run (default 0).
##   FAKE_DOCKER_PS         `docker ps`, one entry per call: 1 reports the container running, 0
##                          not, err fails as an unreachable daemon does. Overrides `ps_running`.
## `docker ps` reports the container running for as many calls as `ps_running` says.

.fake_docker_digest <- paste0(
  "fake.registry/landis@sha256:",
  "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
)

.fake_bin_prelude <- c(
  "#!/bin/sh",
  "state=\"$FAKE_BIN_DIR\"",
  "printf '%s\\n' \"$*\" >> \"$state/$(basename \"$0\")_calls.log\"",
  "## Entry <n> of a comma-separated list; the last entry once the list runs out.",
  "nth() {",
  "  v=$(printf '%s' \"$1\" | cut -d, -f\"$2\")",
  "  [ -n \"$v\" ] || v=$(printf '%s' \"$1\" | awk -F, '{ print $NF }')",
  "  printf '%s' \"$v\"",
  "}",
  "## Count the calls of one kind, so a list can change behaviour from one call to the next.",
  "bump() {",
  "  n=0",
  "  [ -f \"$state/$1.count\" ] && n=$(cat \"$state/$1.count\")",
  "  n=$((n + 1))",
  "  echo \"$n\" > \"$state/$1.count\"",
  "  printf '%s' \"$n\"",
  "}",
  "## The console's version banner, as `dotnet Landis.Console.dll` prints it with no scenario.",
  "banner() {",
  "  v=\"${FAKE_LANDIS_VERSION:-8.0}\"",
  "  if [ \"$v\" = none ]; then",
  "    echo \"/bin/sh: 1: dotnet: not found\"",
  "  else",
  "    echo \"LANDIS-II $v (${v%%.*})\"",
  "    echo \"Error: No scenario file specified.\"",
  "  fi",
  "}"
)

.fake_bin_body <- list(
  docker = c(
    "conflict() {",
    "  echo \"docker: Error response from daemon: Conflict. The container name \\\"/$1\\\" is already in use by container \\\"0123\\\".\" >&2",
    "  exit 125",
    "}",
    "sub=\"$1\"",
    "shift",
    "case \"$sub\" in",
    "  run)",
    "    detach=0; entry=\"\"; mount=\"\"; name=\"\"; prev=\"\"",
    "    for a in \"$@\"; do",
    "      case \"$prev\" in",
    "        --entrypoint) entry=\"$a\" ;;",
    "        -v) mount=\"${a%:*}\" ;;",
    "        --name) name=\"$a\" ;;",
    "      esac",
    "      [ \"$a\" = \"-d\" ] && detach=1",
    "      prev=\"$a\"",
    "    done",
    "    if [ \"$detach\" = 1 ]; then",
    "      case \"$(nth \"${FAKE_DOCKER_POOL_MODE:-ok}\" \"$(bump pool)\")\" in",
    "        ok) echo \"0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef\"; exit 0 ;;",
    "        conflict) conflict \"$name\" ;;",
    "        *) echo \"docker: Error response from daemon: pull access denied\" >&2; exit 125 ;;",
    "      esac",
    "    fi",
    "    if [ \"$entry\" = /bin/sh ]; then",
    "      banner",
    "      exit 1",
    "    fi",
    "    mode=$(nth \"${FAKE_DOCKER_MODE:-complete}\" \"$(bump run)\")",
    "    case \"$mode\" in",
    "      complete)",
    "        sleep \"${FAKE_START_SEC:-0}\"",
    "        echo \"Model run is complete.\"",
    "        sleep \"${FAKE_RUN_SEC:-0}\"",
    "        exit 0 ;;",
    "      fail)",
    "        echo \"Error: the scenario could not be parsed\" >&2",
    "        exit 3 ;;",
    "      conflict) conflict \"$name\" ;;",
    "      hang)",
    "        trap 'rm -f \"$state/run.pid\"; exit 143' TERM",
    "        echo \"Model run is complete.\"",
    "        echo \"$$\" > \"$state/run.pid\"",
    "        i=0",
    "        while [ \"$i\" -lt 300 ]; do sleep 0.1; i=$((i + 1)); done",
    "        rm -f \"$state/run.pid\"",
    "        exit 99 ;;",
    "      fps_ok | fps_benign | fps_serious)",
    "        echo x > \"$mount/FPS_raw_out.csv\"",
    "        echo x > \"$mount/FPS_test_out.csv\"",
    "        case \"$mode\" in",
    "          fps_ok) : > \"$mount/FPS_log.txt\" ;;",
    "          fps_benign) echo \"No substitution factors found for year: 1, market: 300, product: 105\" > \"$mount/FPS_log.txt\" ;;",
    "          fps_serious) echo \"No proportions found for Forest To Mills, year: 3, Man Unit: 1, SpeciesGroup: 99, File: 1\" > \"$mount/FPS_log.txt\" ;;",
    "        esac",
    "        echo \"FPS run finished\"",
    "        exit 0 ;;",
    "      fps_nooutput) exit 0 ;;",
    "      fps_fail)",
    "        echo \"Unhandled exception. System.IO.FileNotFoundException: log_FluxBio.csv\"",
    "        exit 2 ;;",
    "    esac",
    "    exit 0 ;;",
    "  exec)",
    "    banner",
    "    exit \"${FAKE_DOCKER_EXEC_RC:-0}\" ;;",
    "  image)",
    "    if [ \"$FAKE_DOCKER_DIGEST\" = none ]; then",
    "      echo \"Error: No such image\" >&2",
    "      exit 1",
    "    fi",
    "    echo \"$FAKE_DOCKER_DIGEST\"",
    "    exit 0 ;;",
    "  ps)",
    "    if [ -n \"$FAKE_DOCKER_PS\" ]; then",
    "      v=$(nth \"$FAKE_DOCKER_PS\" \"$(bump ps)\")",
    "      if [ \"$v\" = err ]; then",
    "        echo \"Cannot connect to the Docker daemon\" >&2",
    "        exit 1",
    "      fi",
    "      [ \"$v\" = 1 ] && echo \"0123456789ab\"",
    "      exit 0",
    "    fi",
    "    n=$(cat \"$state/ps_running\")",
    "    if [ \"$n\" -gt 0 ]; then",
    "      echo \"$((n - 1))\" > \"$state/ps_running\"",
    "      echo \"0123456789ab\"",
    "    fi",
    "    exit 0 ;;",
    "  stats)",
    "    echo \"${FAKE_DOCKER_STATS:-1.5GiB / 10GiB}\"",
    "    exit 0 ;;",
    "  stop)",
    "    ## Only ever the hanging run this test's fake started, recorded in this test's state dir.",
    "    [ -f \"$state/run.pid\" ] && kill -TERM \"$(cat \"$state/run.pid\")\" 2>/dev/null",
    "    exit 0 ;;",
    "  pull)",
    "    exit \"${FAKE_DOCKER_PULL_RC:-0}\" ;;",
    "esac",
    "exit 0"
  ),
  dotnet = c(
    "if [ \"$#\" -le 1 ]; then",
    "  banner",
    "  exit 1",
    "fi",
    "echo \"Model run is complete.\"",
    "sleep \"${FAKE_RUN_SEC:-0}\"",
    "exit \"${FAKE_DOTNET_RC:-0}\""
  ),
  rsync = c(
    "rc=$(nth \"${FAKE_RSYNC_RC:-0}\" \"$(bump rsync)\")",
    "if [ \"$rc\" != 0 ]; then",
    "  echo \"rsync: fake transfer error (code $rc)\" >&2",
    "  exit \"$rc\"",
    "fi",
    "src=\"\"; dst=\"\"",
    "for a in \"$@\"; do src=\"$dst\"; dst=\"$a\"; done",
    "mkdir -p \"$dst\" && cp -R \"$src\". \"$dst\""
  )
)

## Put fake `tools` first on PATH for the calling test, with the FAKE_* variables in `...` (named
## character values). Also pins the settings that would otherwise leak in from a user's session: no
## startup jitter, and the version check on. Returns the stub directory, for `fake_calls()`.
local_fake_bin <- function(
  tools = c("docker", "dotnet"),
  ...,
  ps_running = 0L,
  .local_envir = parent.frame()
) {
  testthat::skip_on_os("windows")
  dir <- withr::local_tempdir("fakebin_", .local_envir = .local_envir)
  for (tool in tools) {
    path <- file.path(dir, tool)
    writeLines(c(.fake_bin_prelude, .fake_bin_body[[tool]]), path)
    Sys.chmod(path, "0755")
  }
  writeLines(as.character(ps_running), file.path(dir, "ps_running"))
  withr::local_envvar(
    c(
      PATH = paste(dir, Sys.getenv("PATH"), sep = .Platform$path.sep),
      FAKE_BIN_DIR = dir,
      FAKE_DOCKER_DIGEST = .fake_docker_digest,
      LANDIS_STARTUP_JITTER = "0",
      vapply(list(...), as.character, character(1))
    ),
    .local_envir = .local_envir
  )
  withr::local_options(landisutils.skip_version_check = FALSE, .local_envir = .local_envir)
  invisible(dir)
}

## The argument lines a fake tool was called with, one per call.
fake_calls <- function(dir, tool = "docker") {
  f <- file.path(dir, paste0(tool, "_calls.log"))
  if (file.exists(f)) readLines(f, warn = FALSE) else character(0)
}

## Evaluate `code`, muffling its messages and returning them with its value.
capture_run_messages <- function(code) {
  msgs <- character()
  value <- withCallingHandlers(code, message = function(m) {
    msgs <<- c(msgs, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  list(value = value, messages = msgs)
}

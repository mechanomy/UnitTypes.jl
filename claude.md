# Task

# Standing instructions:
* Prefer camelCase formatting of variable, function, class, file and other names
* Don't break lines, don't line wrap in comments; each sentence on its own line, never wrapped across two lines and never crammed together onto one.
* Don't use underscores in variable names or strings
* As you work append high-level progress remarks in a 'commitMessage.md' text file
* Use TestItems and TestItemRunner
* Locate testitem blocks immediately after the code they test
* In the commitMessage, include the date, model identifier, and effort level.
* Think about the task, analyze the codebase, and ask questions before working.

# Testing
This package can be tested from the command line by `julia --project=test test/runtests.jl`
Individual modules can be tested by filtering by file name, as in test/runtests.jl.

## Verify the CI platforms before the final commit
CI (.github/workflows/CI.yml) runs Julia 'lts' (1.10) and '1' (latest) on Linux and Windows, so passing locally on the latest Julia is not enough.
Before the final commit of a change, run the tests on the LTS Julia too, from a clean copy without the 1.13-resolved Manifest.toml: `juliaup add 1.10`, `git ls-files -z | tar -c --null -T - | tar -x -C <scratch dir>` (copies the working tree's tracked files, uncommitted edits included; add any new files), then in that directory `julia +1.10 --project=. -e 'import Pkg; Pkg.test()'`.
Windows cannot be run here, so review changes for platform assumptions: path separators (use joinpath), the load path separator (';' on Windows, ':' elsewhere), line endings, and file locking.
Measure allocations inside a function, not on a global, since Julia 1.10 boxes results of calls on non-constant globals.

## Waiting on other processes and precompile locks
Before waiting on another process or a precompile lock, check that it is alive and making progress: `ps -o pid,ppid,etime,pcpu,stat -p <pid>`.
PPID 1 means the process is orphaned, and 0% CPU over time means it is stalled.
For a precompile lock, check the age of the pidfile in ~/.julia/compiled/v1.13/<Pkg>/*.pidfile and whether the PID it names is alive.
While waiting, poll about every 30 s with a stall limit: after 3 to 5 minutes with no CPU progress, stop and report to the user.
Never wait with an open-ended loop such as `until ! pgrep ...`.
After tests that launch Julia, check for compile workers you orphaned, and ask the user before killing any process.

# Performance
Maintain zero allocations via benchmark/benchmark.jl; run it by cd() into `benchmark/` then `julia --project benchmark.jl`.

# CI execution time

One measured opportunity in `.github/workflows/test.yml`. Fetch the pinned Cort and ansi repositories concurrently in their separate runner temporary directories. Wait for both processes and propagate either failure before running make. Keep the eight Emacs versions independent.

| Trial | Serial seconds | Concurrent seconds | Saved seconds |
| --- | ---: | ---: | ---: |
| 1 | 1.264205 | 0.681172 | 0.583033 |
| 2 | 0.723463 | 0.622700 | 0.100763 |
| 3 | 0.757469 | 0.405992 | 0.351477 |

The median paired saving is **0.351477 seconds per job**, or an estimated 2.811816 aggregate runner seconds across eight jobs at that rate. These Cloud VM measurements exclude queue time. GitHub network latency and matrix overlap determine actual elapsed savings.

Each trial uses one then two Python worker threads, timing both repositories together with perf_counter. Each worker uses a fresh temporary directory and runs git init -q, git fetch -q --depth=1 URL SHA and git checkout -q --detach FETCH_HEAD with the workflow URLs and pins in baseline.json.

No explicit dependency cache covers these shallow fetches or the lint package refresh. Cache overhead and freshness costs are unmeasured. Both 31.1 jobs compile ppp.el in isolated workspaces for different checks. There is no explicit Nix or Cargo build, single-job restriction or CI tool compilation. PR cancellation and job timeouts are absent. Savings depend on superseded or stalled runs and are excluded.

Both action references use release tags matching actions.lock. Workflow and lockfile remain unchanged.

WORKFLOW_ACTIONS_LOCK_NEEDED: no

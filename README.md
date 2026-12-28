<div align="center">

# 🚀 Web Frameworks Benchmark

**A community-maintained, reproducible comparison of backend web frameworks**

[Explore the results](https://web-frameworks-benchmark.netlify.app/) · [Add a framework](CONTRIBUTING.md) · [Report a problem](https://github.com/the-benchmarker/web-frameworks/issues) · [Join the discussion](https://github.com/the-benchmarker/web-frameworks/discussions)

[![CI](https://github.com/the-benchmarker/web-frameworks/actions/workflows/ci.yml/badge.svg)](https://github.com/the-benchmarker/web-frameworks/actions/workflows/ci.yml)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)
[![GitHub stars](https://img.shields.io/github/stars/the-benchmarker/web-frameworks?style=flat)](https://github.com/the-benchmarker/web-frameworks/stargazers)
[![Contributors](https://img.shields.io/github/contributors/the-benchmarker/web-frameworks)](https://github.com/the-benchmarker/web-frameworks/graphs/contributors)

</div>

From established full-stack platforms to small HTTP routers, this repository puts hundreds of implementations behind the same tiny API and runs them in isolated containers. Today, it makes a focused part of web-stack performance easier to measure, reproduce, and discuss. The longer-term goal is a comprehensive, evidence-based guide that helps businesses choose a backend framework—not merely a leaderboard that declares one universal winner.

> [!IMPORTANT]
> These are minimal HTTP throughput and latency tests, not a substitute for profiling a production application. Framework features, maintainability, ecosystem, security, database access, and your real workload all matter.

## 🧪 Benchmark contract

**Framework submissions must implement the [v2 benchmark contract](SCENARIO.md#v2-six-route-scenario). V1 submissions are no longer accepted.**

Every implementation listens on port `3000`. Existing v1 implementations use these legacy routes:

| Method | Route | Expected status | Expected body |
|:--|:--|:--:|:--|
| `GET` | `/` | `2xx` | Empty |
| `GET` | `/user/:id` | `2xx` | The `id` path parameter |
| `POST` | `/user` | `2xx` | Empty |

Before a v1 implementation is benchmarked, the shared [Gherkin contract](.spec/v1/routing.feature) verifies these routes. The benchmark runs each [measured route](#measured-routes) for 15 seconds using `zrk --closed` and keep-alive, and records JSON reports. Concurrency and routes are configurable.

### Migrating an implementation to v2

V2 is the default contract. At this revision, **16 of 442 framework
implementations use v2** and **426 still select v1** in their framework
`config.yaml` files. To migrate a v1 implementation:

1. Update the app to implement the six core routes and validation rules in the
   [v2 scenario](SCENARIO.md). In particular, `/user/{id}` returns a JSON ID,
   and v2 adds JSON serialization, JSON deserialization, and multipart upload.
   Implement [deep routing](SCENARIO.md#deep-routing) and set top-level
   `deep_routing: true` to enable its correctness checks during the rollout.
2. Remove the top-level `specs: v1` line from its `config.yaml`. Omission selects
   v2; adding `specs: v2` is unnecessary.
3. Regenerate its commands and run the full correctness suite:

   ```bash
   bundle exec rake config
   make -f <language>/<framework>/.Makefile test
   ```

The test target checks the selected v2 contract before benchmarking.

Each framework's `config.yaml` selects its contract with a top-level `specs: v1`
or `specs: v2`. Only the selected contract's tests run; omitting `specs`
defaults to v2. Rails selects the [v2 scenario](SCENARIO.md). Generate the
commands before building the implementation:

```bash
bundle exec rake config
make -f ruby/rails/.Makefile build
make -f ruby/rails/.Makefile test
```

The contract runner reads the framework config and executes the matching
Gherkin features with Cucumber. Repository unit tests run separately with
`bundle exec rspec .spec`. V2 fixture mounts are included when the selected
contract is v2, including when `specs` is omitted.
Request bodies and varying inputs are controlled by Lua scripts in
[`.load_scripts/`](.load_scripts/), shared by warmup and both measurement
passes. Deserialization has no query parameters or seed: its JSON body contains
exactly 100 items. Serialization takes only an eight-letter lowercase `seed`.
Every request advertises identity encoding; specs also advertise compression to
verify that responses stay uncompressed.

| Lua script | Routes |
|:--|:--|
| `default.lua` | `GET /`, `GET /user/42` (v1) |
| `user_post.lua` | `POST /user` with an empty `text/plain` body |
| `deep_capture.lua` | Deep GET with two changing eight-digit captures |
| `user_id.lua` | `GET /user/:id` |
| `serialization.lua` | `GET /serialization` |
| `deserialization.lua` | `POST /deserialization` |
| `upload.lua` | `POST /upload` |

#### Measured routes

Until every implementation uses v2, the results rank v1 and v2
implementations together, so every implementation is measured on the same two
routes: `GET /` and `POST /user`, which require the same response under both
contracts. `GET /user/:id` is checked by both correctness suites but not
measured: v1 returns the ID as plain text, while v2 validates it and returns
JSON, so ranking v1 and v2 implementations on it would compare different work.
The v2 workloads (dynamic routing, JSON serialization, JSON deserialization,
and multipart uploads) are measured once every implementation uses v2.
The exact mapping used by command generation is in
[`.tasks/workloads.rb`](.tasks/workloads.rb).

#### Comparing v2 routers

Generate commands with `ROUTES=v2-routing bundle exec rake config`. For v2
frameworks with `deep_routing: true` (initially `go/nethttp`), this selects
seven separate GET measurements. Compare the root and shallow ID with the
deep static and two-capture paths, then compare an early miss (`/missing`)
with a final-segment miss on each deep path. The two-capture hit and miss
replay the same sequence of organizations and releases, changing only the last
segment from `summary` to `history`. The fixed paths use `default.lua`.
Other implementations keep the two shared measurements.

Run the correctness suite first to verify the expected 404s. The routing
comparison writes raw reports under `.routing-results/<concurrency>/` in the
framework directory. zrk counts 404s as HTTP errors, so these reports stay
outside the results importer. Compare achieved rates and latency directly.
Miss timings include the framework's error response.

To test an already running implementation directly:

```bash
LANGUAGE=ruby FRAMEWORK=rails BENCHMARK_URL=http://127.0.0.1:3000 bundle exec ruby .spec/run.rb
```

Set `LANGUAGE` and `FRAMEWORK` to the server under test. An implementation must
pass the full selected correctness suite before its results are collected;
`ROUTES` only limits which workloads are measured.

Collected fields include requests per second, total data received, run duration, and the p50, p75, p90, and p99 latency percentiles. Benchmark configuration is generated from three YAML layers:

```text
config.yaml                  # provider and global settings
<language>/config.yaml       # language image, runtime, and engine settings
<language>/<framework>/config.yaml
                             # framework version, files, command, and overrides
```

## 📊 Results

The latest published results are available on the [Web Frameworks Benchmark dashboard](https://web-frameworks-benchmark.vercel.app). Each result should be read in the context of its framework version, runtime or server variant, concurrency, benchmark revision, and hardware.

For a fair interpretation:

- compare runs produced by the same benchmark revision and machine;
- check the selected runtime/server variant, not only the framework name;
- treat small differences as noise until repeated;
- do not extrapolate this minimal API test to database-heavy or full application workloads.

## 🗺️ Roadmap

The project is evolving from a focused HTTP performance benchmark into a broader decision-support guide for organizations choosing a backend framework. The intended presentation is inspired by the clarity of quadrant-based market analysis, but the evaluation model will be designed specifically for backend frameworks and backed by transparent, reproducible evidence. This project is independent and is not affiliated with or endorsed by Gartner.

+ [ ] ⚡ Use a modern **load generator**, please follow discussion in https://github.com/the-benchmarker/web-frameworks/discussions/8088
+ [ ] 🔧 Optimize implementations, please follow discussion in https://github.com/the-benchmarker/web-frameworks/discussions/8093
+ [ ] 🏗️ Build a real infrastructure using an public cloud
+ [ ] ⚖️  Check HTTP compliance for each framework here
+ [ ] 🧭 Build a framework decision model
+ [ ] 💼 Publish a practical business guide

## 🏃 Run an implementation locally

### 📋 Requirements

- Git
- Docker
- Ruby and Bundler (CI uses Ruby 4)
- [`zrk`](https://github.com/zoxy-io/zrk) on `PATH`
- `jq`

Install the Ruby dependencies and generate the Dockerfiles and Makefiles:

```bash
git clone https://github.com/the-benchmarker/web-frameworks.git
cd web-frameworks
bundle install
bundle exec rake config
```

Run the helper tests with:

```bash
bundle exec rspec .spec
```

Then choose an implementation—for example, `javascript/fastify`—and use its generated Makefile:

```bash
make -f javascript/fastify/.Makefile build
make -f javascript/fastify/.Makefile test
make -f javascript/fastify/.Makefile warmup
mkdir -p javascript/fastify/.results/10
make -f javascript/fastify/.Makefile collect
make -f javascript/fastify/.Makefile unbuild
```

Results are written beneath `<language>/<framework>/.results/`. Generated targets also include `clean` for removing the framework container.

To debug an implementation by hand, `run` builds its image and keeps the container in the foreground, listening on port `3000`, until you press `Ctrl+C`:

```bash
make -f javascript/fastify/.Makefile run
```

### 🎛️ Customize a run

The generator accepts comma-separated concurrency levels and routes. Set them while generating the Makefiles:

```bash
CONCURRENCIES=64,256,512 \
ROUTES='GET:/,GET:/user/42,POST:/user' \
bundle exec rake config
```

Then run the same `collect` target. Route entries use the `METHOD:/path` form.

Docker is the default container provider. To generate Makefiles that invoke
[Kiri](https://runkiri.com) instead, install and start Kiri, then generate them
with:

```bash
PROVIDER=kiri bundle exec rake config
```

The generated build, run, clean, teardown, and CPU-sampling commands use
Kiri's CLI. Kiri does not support `--cpuset-cpus`, so its generated commands
omit `SERVER_CPUS` pinning. Run `bundle exec rake config` again to regenerate
the default Docker commands.

On Linux, Kiri builds use a dedicated `web-frameworks-kiri` Buildx builder
with host networking for both the builder and build steps. This avoids DNS
timeouts when the host restricts forwarding from Kiri's bridge. The builder
is created automatically and reused without changing your selected builder.
Build results are explicitly loaded into Kiri so the subsequent run can find
the image.
Linux runs also omit port publishing with host networking to avoid binding
the server's port twice.

The load generator runs closed-loop over keep-alive connections: every connection sends its next request as soon as the previous response arrives, so the reported rate is the framework's sustained throughput for the whole run. Three more variables control where that work runs:

- `THREADS` sets how many load threads zrk uses. It defaults to the cores in `LOAD_CPUS`, or every host core when unset. zrk's own default of 2 threads is far too few to saturate a fast server.
- `SERVER_CPUS` and `LOAD_CPUS` take cpuset specs such as `0-3` and `4-15`. They pin the framework container (`--cpuset-cpus`) and the load generator (`taskset`) to disjoint cores so neither can steal cycles from the other. The framework container also sees `SERVER_CPUS` as its list of online CPUs (`/sys/devices/system/cpu/online`). `--cpuset-cpus` alone leaves the whole host listed there, so a server that starts one worker per online CPU would start one per host CPU inside the smaller set, while a server that counts the CPUs it may run on starts one per allotted CPU. With the list replaced, both start the same number.
- `LATENCY_RATE` adds a second pass per route at a fixed request rate. The closed-loop run reports throughput and latency at saturation; this pass reports latency at a defined load, with coordinated-omission correction. `LATENCY_RATE=50%` uses half of each framework's own closed-loop rate, so every framework is measured inside what it can sustain; `LATENCY_RATE=20000` uses the same absolute rate for all. The results land in `<route>_latency.json` and are imported as `latency_at_rate_*` metrics, separate from the headline rate. It doubles the collect time and is off by default.

Every `collect` run also writes `.results/<concurrency>/saturation.json`: the share of its allotted CPU the server actually used, and the number of cores it kept busy. Once results are exported to `data.json`, `bundle exec rake db:check_saturation` lists the runs where the server stayed below 50%, which for a multi-core server means something else, usually the load generator, was the bottleneck and the number does not describe the framework. Read the share together with the cores: a single-threaded server pegging one core of sixteen shows a 6% share while being bound on that core.

`db:raw_export` compares a new export with the `data.json` it replaces and writes nothing when the two cannot share a board: more than a tenth of the frameworks missing, servers given different CPU allotments (pinned and unpinned), or frameworks re-measured with unchanged code needing more than 15% more or less server CPU per request than before. A cheaper host passes when every framework was re-measured. Set `ACCEPT_RESULTS=1` when the change is intended, for example after a harness change.

Create a matching `.results/<concurrency>` directory for every configured concurrency level before collecting results; the batch runner does this automatically for its predefined levels.

> [!CAUTION]
> A full benchmark consumes substantial CPU, memory, time, network bandwidth, and container storage. Start with one implementation and keep the load generator separate from services you care about.

### 🔬 What a run measures

Every number on the board comes from one load model, so it helps to know what it is before comparing two of them.

- **Closed loop over keep-alive connections.** `zrk --closed -c N` opens N connections and each one sends its next request the instant the previous response arrives. The only knob is N. `total_requests_per_s` is `requests / duration` over the whole run, and the latency columns are the per-request service time at that concurrency. Under a closed loop a saturated server queues requests inside the N connections, so latency at c=512 is mostly queueing; that is expected and comparable across frameworks at the same N.
- **Latency at a defined load** is a separate, optional pass (`LATENCY_RATE`, see above): open loop at a fixed rate, with coordinated-omission correction. It answers a different question and never changes the headline rate.
- **The generator is sized to saturate the server.** zrk runs `THREADS` load threads (every core in `LOAD_CPUS`, or every host core), and `SERVER_CPUS` / `LOAD_CPUS` keep the two on disjoint cores. Roughly three generator cores per server core are needed before a fast server saturates.
- **Every run says whether it was valid.** `saturation.json` records the share of its allotted CPU the server burned and the cores it kept busy. Above 75% the server was the bottleneck and the number is the framework's; below 50% something else was, usually the generator or the network path, and the number describes that instead. A single-threaded server pegging one core of many shows a low share while being bound on that core: read the share and the cores together. `bundle exec rake db:check_saturation` lists the runs to distrust.

**Why the figures moved.** The method changed in 2026 and results from different revisions are not comparable, which is what the reading guidance under Results means by "same benchmark revision":

| Period | Generator and load model | What the headline rate meant |
|---|---|---|
| until 2026-08 | `oha`, closed loop, a new connection per request | accept + request cost, dominated by connection setup |
| 2026-09-02 to 2026-09-15 | `zrk`, linear ramp to 500k req/s over keep-alive | the last one-second window of the ramp; latency was schedule backlog |
| from this revision | `zrk --closed`, keep-alive, sized and pinned generator, validity probe | whole-run sustained rate at N connections, with latency at that N |

## 🤝 Add or update a framework

Contributions are welcome: new frameworks and variants, dependency updates, correctness fixes, documentation, and benchmarking improvements all help.

A typical implementation lives in `<language>/<framework>/` and contains:

- a `config.yaml` describing its version, website, files, startup command, and engine variants;
- the smallest application that fulfills the [v2 benchmark contract](SCENARIO.md#v2-six-route-scenario);
- dependency manifests or lockfiles required for a reproducible container build.

To validate a contribution:

```bash
bundle exec rake config
make -f <language>/<framework>/.Makefile build
make -f <language>/<framework>/.Makefile test
make -f <language>/<framework>/.Makefile unbuild
```

Read [CONTRIBUTING.md](CONTRIBUTING.md) before opening a pull request, and follow the [Code of Conduct](CODE_OF_CONDUCT.md). If you maintain the framework you are adding, mention that in the PR—it helps reviewers evaluate idiomatic configuration and tuning.

Dependency updates run daily through the open source Renovate CLI. To activate the
workflow, add a repository Actions secret named `RENOVATE_TOKEN` containing a
dedicated bot account's token (not `@waghanza`); a classic PAT needs `repo` and
`workflow` scopes to update both dependencies and GitHub Actions.
The workflow can also be started from the Actions tab. Renovate scans every
supported manifest in the repository, including npm, Cargo, Composer, Bundler,
Go, Maven, Gradle, Python, Dart, Swift, and Mix files. A custom rule covers
GitHub-hosted Crystal shards. Renovate opens PRs and requests reviewers listed
in the language or framework `config.yaml`, falling back to `@waghanza` when
neither config lists reviewers. Framework reviewers override language reviewers.
Renovate does not enable auto-merge; dependency update PRs must be merged manually
after required status checks and reviews pass.
Framework `config.yaml` versions annotated with a
`renovate:` comment are updated alongside their dependency manifests.
DUB, Nimble, and Julia package manifests still need manual updates because
Renovate has no built-in manager for those formats.

## 🗂️ Repository map

| Path | Purpose |
|:--|:--|
| `<language>/<framework>/` | Framework implementation and configuration |
| `.spec/` | Shared HTTP correctness contract |
| `.load_scripts/` | Lua scripts for request bodies and varying inputs |
| `.tasks/` | Configuration, CI, collection, cloud, and database tasks |
| `.github/workflows/ci.yml` | Changed-implementation CI matrix |
| `config.yaml` | Global providers and execution templates |
| `data.json` / `data.min.json` | Published benchmark dataset |
| `run.sh` | Batch runner for all, one language, or one framework |

## 💖 Sponsors

Sponsors help cover benchmark infrastructure, repeated test runs, result hosting, and the maintenance involved in keeping hundreds of implementations current.

![Neon](./.assets/neon.svg)

To sponsor hardware, cloud credits, hosting, or ongoing development, [start a sponsorship discussion](https://github.com/the-benchmarker/web-frameworks/discussions/new?category=general). Sponsor names and links can be added here with the sponsor's approval; support never affects benchmark rankings or inclusion decisions.

## 💬 Community and support

- Use [GitHub Discussions](https://github.com/the-benchmarker/web-frameworks/discussions) for methodology, ideas, and general questions.
- Use [GitHub Issues](https://github.com/the-benchmarker/web-frameworks/issues) for reproducible bugs and framework failures.
- Use pull requests for implementation and documentation improvements.

Please include the framework path, runtime variant, host architecture, Docker version, commands used, and relevant logs when reporting a benchmark problem.

## 📄 License

This project is available under the [MIT License](LICENSE).

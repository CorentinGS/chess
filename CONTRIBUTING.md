# Contributing

This project is maintained by humans, in their free time. These rules exist
to keep that sustainable. They are not a judgment on the tools you use.

## Before opening a pull request

- Open an issue first for any bug fix or feature that has not already been
  discussed. Describe the problem, how to reproduce it, and your proposed
  approach. Wait for a maintainer's feedback before writing code.
- One pull request per issue, one concern per pull request. Small, focused
  diffs are reviewed faster.
- New contributors are limited to one open pull request at a time. After two
  merged pull requests, you become a trusted contributor and this limit is
  lifted.

Typo and documentation-only fixes are exempt from the issue and test
requirements.

## What a pull request must contain

- A test that fails before your change and passes after, demonstrating the
  problem you are fixing.
- A disclosure section: which AI tools you used, if any, and to what extent;
  which tests you ran and which you did not.
- An author who can explain the change. You must be able to describe what
  your diff does and how it interacts with the rest of the codebase without
  AI assistance, and to iterate on review feedback yourself.

## AI-assisted contributions

AI assistance is welcome under these conditions. What is not accepted is
submitting generated code you cannot explain, or opening pull requests at a
pace no human review can follow.

## Maintainer rights

Maintainers may close any pull request without detailed justification, and
may close repeated unsolicited or automated contributions without reviewing
them. There is no entitlement to a review or a response time. Undisclosed
AI use, fake accounts, or malicious code will be reported.

Maintainers are exempt from these rules and use AI tools at their own
discretion.

## Development

```bash
git clone https://github.com/corentings/chess
cd chess
go test ./...
```

## Linting

Run `golangci-lint` before submitting changes:

```bash
golangci-lint run
```

## Benchmarks

Benchmarks live alongside the code in `_test.go` files. Run them with:

```bash
go test -bench=.
```

### Comparative benchmarking with benchstat

To compare performance between two versions (e.g., before and after a change),
use [`benchstat`](https://pkg.go.dev/golang.org/x/perf/cmd/benchstat):

```bash
# Install benchstat (once)
go install golang.org/x/perf/cmd/benchstat@latest

# Capture baseline on the reference commit
git stash
git checkout <base-commit>
go test -bench=. -count=10 > base.txt
git checkout -
git stash pop

# Capture new measurements on your branch
go test -bench=. -count=10 > new.txt

# Compare
benchstat base.txt new.txt
```

`-count=10` runs each benchmark ten times so benchstat can compute statistical
significance. For noisy environments, increase the count.

### Perft regression testing

The `perft_test.go` file contains perft (performance test) cases that verify
move-generation correctness against known node counts. These run as part of
`go test ./...` and should always pass.

---
name: tdd-titan
description: Test-driven development using the red-green-refactor loop. Use when the user wants to build features or fix bugs via TDD, mentions "red-green-refactor", wants integration-style tests, or asks for test-first development. Enforces vertical slicing — one test, one implementation, repeat.
---

# Test-Driven Development

## What a good test is

Tests verify behavior through public interfaces, not implementation details. Code can change entirely; tests should not. A good test reads like a specification and survives refactors.

See [tests.md](tests.md) for examples and [mocking.md](mocking.md) for mocking rules.

## Seams

A **seam** is the public boundary where behavior is observed without reaching inside. Tests live only at agreed seams, so effort lands on critical paths and complex logic rather than every edge case.

Before writing any test, list the seams under test, each with a one-line note on what it catches and what it misses. Agree them according to the invocation mode:

- Standalone: confirm the seams with the user before writing code.
- Composed in a workflow: derive the seams from the intent and acceptance criteria the workflow already established. Do not prompt; record the chosen seams in the result.

## Anti-patterns

- **Implementation-coupled:** mocks internal collaborators, tests private methods, or verifies through a side channel. It breaks on refactor when behavior has not changed.
- **Tautological:** the expected value is recomputed the way the code computes it, so the test passes by construction. Expected values come from an independent source: a known literal, a worked example, the spec.
- **Horizontal slicing:** all tests first, then all implementation. Bulk tests verify imagined behavior and commit to structure before it is understood.

## Loop

1. **Tracer bullet.** One test for one behavior at one seam. Confirm it fails for the expected reason.
2. **Green.** Write only enough code to pass it. No anticipated tests, no speculative features.
3. **Repeat** one slice at a time, each test responding to what the last cycle taught.
4. **Refactor** only when all tests are green: remove duplication, deepen modules. Run the tests after each step.


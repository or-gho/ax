# `test/` Box

**Purpose:** Unit and end-to-end tests for all framework components.

**Owns:**
- Unit tests for individual modules
- Integration tests for component interactions
- End-to-end tests for complete request/response cycles
- Test utilities and fixtures

**Does not do:**
- Shipping with the library (test code is not part of the distribution)
- Production code execution

**Inputs:** Framework components and their specs

**Outputs:** Test results and coverage reports

**Depends on:**
- All framework boxes (`io/`, `http1/`, `core/`, `router/`, `middleware/`, `extract/`, `myframework`)
- Testing framework (e.g., QCheck, Alcotest, etc.)

**Depended on by:** CI/CD pipeline

**Invariants:**
- All tests must pass before release
- Test coverage must meet minimum thresholds
- Tests must be isolated and deterministic

**Children:**
- `unit/` - Unit tests for individual modules
- `integration/` - Integration tests for component interactions
- `e2e/` - End-to-end tests for complete flows
- `fixtures/` - Test fixtures and data

**Open questions:**
- What testing framework to use?
- What's the minimal test coverage requirement?
- How to handle flaky tests?

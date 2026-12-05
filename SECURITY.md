# Security Policy

CGNS is maintained by a small group of volunteers and part-time contributors.
There is no dedicated security team and no funded response process. This
policy describes what we can realistically commit to, so that reporters know
what to expect.

## Supported Versions

Only the `develop` branch and the
[latest release](https://github.com/CGNS/CGNS/releases/latest) are supported.
Security fixes go into `develop` and ship in the next release. We do not
backport fixes to older releases; please upgrade.

## Reporting a Vulnerability

**Please do not open a public issue for a security problem.**

Report it privately through GitHub:
**[Report a vulnerability](https://github.com/CGNS/CGNS/security/advisories/new)**
(the *Security* tab of this repository, then *Report a vulnerability*).

Please include:

- The CGNS version or commit, the I/O backend (ADF or HDF5, and the HDF5
  version), and the platform and compiler.
- The smallest reproducer you can make: usually a `.cgns` file, plus the
  API call or tool command that triggers the problem.
- What happens: a crash, a sanitizer report (ASan/UBSan/Valgrind output),
  or the incorrect behavior you observed.
- Whether you plan to disclose it publicly, and when.

## What to Expect

We will do our best, but these are targets, not guarantees:

- **Acknowledgement:** within 14 days.
- **Initial assessment** (whether we can reproduce it and consider it in
  scope): within 30 days.
- **Fix:** depends on severity and on maintainer availability. Serious memory
  safety problems in the core library get priority.
- **Disclosure:** we follow coordinated disclosure with a default window of
  90 days from the report. If we need more time we will say so; if a fix is
  ready sooner we will publish sooner.

When a fix is released we publish a GitHub Security Advisory and request a
CVE through GitHub where appropriate. Reporters are credited unless they ask
not to be.

If you get no response within 14 days, please follow up on the same advisory
thread.

## Scope

CGNS files are often exchanged between organizations, so we treat the
**library reading a malformed or hostile file** as the main attack surface.

In scope:

- Memory safety bugs (buffer overflows, out-of-bounds reads or writes,
  use-after-free, double free, integer overflow leading to any of these)
  in `libcgns`, including the ADF and HDF5 I/O layers and the Fortran
  interface, triggered by opening or reading a CGNS file.
- The same classes of bug in the installed command-line utilities under
  `src/tools` and `src/cgnstools`.

Usually handled as ordinary bugs (please open a normal issue):

- Crashes caused by a caller passing invalid arguments to the API, such as
  NULL pointers or buffers smaller than the documented size. The library
  trusts its caller.
- Excessive memory or CPU use on a large or unusual file, unless it leads to
  memory corruption.
- Assertion failures or clean error returns on malformed files.
- Bugs in example programs, tests, and build scripts.

Out of scope:

- Vulnerabilities in HDF5 itself. Please report those to the
  [HDF Group](https://github.com/HDFGroup/hdf5/security). If a CGNS file is
  the trigger, tell us as well so we can add a check on our side.
- Vulnerabilities in other third-party dependencies (Tcl/Tk, MPI, zlib, and
  so on), unless CGNS uses them incorrectly.

## Fuzzing and Automated Reports

Fuzzer and static-analysis findings are welcome, but our time is limited.
Before reporting, please:

- Reproduce the problem against current `develop`; many older findings have
  already been fixed.
- Group crashes with the same root cause into one report.
- Include the input file. A stack trace without a reproducer is often not
  actionable for us.
- Confirm the finding yourself. We may close unverified or machine-generated
  reports that do not reproduce.

## Hardening Already in Place

CI builds every change under AddressSanitizer and Valgrind, runs CodeQL and
SonarQube static analysis, and runs a weekly stress test that opens corrupted
files. This reduces, but does not remove, the chance of memory safety bugs.

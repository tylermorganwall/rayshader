"""Stream pkgdown output with elapsed wall time and reference-page durations."""

import re
import sys
import time

started = time.monotonic()
reference_started = {}

for line in sys.stdin:
    now = time.monotonic()
    line = line.rstrip("\r\n")
    # Keep terminal styling in the log, but ignore it when matching paths.
    plain = re.sub(r"\x1b\[[0-?]*[ -/]*[@-~]", "", line)
    reading = re.fullmatch(r"\s*Reading man/(.+)\.Rd\s*", plain)
    writing = re.fullmatch(r"\s*Writing reference/(.+)\.html\s*", plain)
    if reading:
        reference_started[reading[1]] = now
    elif writing and writing[1] in reference_started:
        duration = now - reference_started.pop(writing[1])
        line += f" (page: {duration:.2f}s)"
    print(f"[+{now - started:.2f}s] {line}")

print(f"pkgdown elapsed: {time.monotonic() - started:.2f}s")

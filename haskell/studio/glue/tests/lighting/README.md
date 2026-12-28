# Lighting · Circuit and report tests

Two entry modules check successive stages of the pipeline. One compares
structured data. The other supplies independent fixtures for the renderer.

## Rule validation

[tests.lighting.tests](tests.md) contains 31 scenarios. The local expectation
helper compares full values, including result order. Failed cases preserve
the case name, expected value and actual value.

| Change to the input | Expected outcome |
| --- | --- |
| Reverse both endpoints in every row | The circuit still matches |
| Remove PE | The protective connection is missing from the cable |
| Move the neutral to the protective bus | The core exists, but its terminal pair is wrong |
| Assign one channel twice | Both lighting groups receive a finding |
| Share one breaker across two lines | Its missing rating is reported once |
| Substitute a breaker and remove two rows | All three findings appear in equipment, core and jumper order |

## CLI output

[tests.lighting.report_cases](report_cases.md) builds two branches with their
own device IDs, channel numbers, outgoing breaker terminals and marking modes.
Each has a complete report and a second report with the jumper removed.

The Haskell driver in `haskell/studio/test/Main.hs` derives the expected text
from the original branch and policy. It compares the full output and exit
status, catching cases such as a correct label printed against the wrong run.

[Running Studio tests](../README.md) · [Reference project](../../lighting/project.md)

---

[↑ tests](../README.md)

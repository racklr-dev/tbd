Feature: Coverage tags triangulate against real vars
  Every @covered-by* tag names a var that must exist. The runner checks
  this bidirectionally: a tag with no var fails the check, and a var with
  no tag fails the check. The check runs in a mode of its own so a
  pre-triangulated file (tags written, vars not yet) produces actionable
  "missing var" diagnostics rather than a run failure.

  @covered-by-test tbd.triangulate-test/missing-flags-dangling-tag
  Scenario: A tag with no matching var is reported
    Given a feature tagged "@covered-by-test tbd-test/nope"
    And no var "tbd-test/nope" exists
    When the runner checks triangulation
    Then the check fails with exit code 3
    And the message names "tbd-test/nope"
    And the message names the feature file and line

  @covered-by-test tbd.triangulate-test/orphan-var-is-reported
  Scenario: A var with no matching tag is reported
    Given a var "tbd-test/orphan" exists
    And no feature tags "@covered-by-test tbd-test/orphan"
    When the runner checks triangulation
    Then the check fails
    And the message names "tbd-test/orphan"

  @covered-by-test tbd.triangulate-test/tag-module-must-match-directory
  Scenario: A tag whose module disagrees with its directory is reported
    Given "spec/harness/x.feature" tags "@covered-by-test tbd-test/foo"
    When the runner checks triangulation
    Then the check fails
    And the message explains that the tag's module does not match the directory

  @covered-by-test tbd.triangulate-test/helper-file-is-exempt
  @covered-by-test tbd.triangulate-test/does-not-resolve-a-missing-var
  @covered-by-test tbd.triangulate-test/resolves-a-real-var
  Scenario: Helper features do not require coverage tags
    Given a "@helper" feature with no @covered-by* tags
    When the runner checks triangulation
    Then the check passes

  @covered-by-test tbd.triangulate-test/triangulation-does-not-execute-scenarios
  Scenario: The check mode does not run scenarios
    Given a feature whose scenarios would fail if executed
    When the runner checks triangulation
    Then no scenario from that feature is executed

  @covered-by-test tbd.triangulate-test/triangulation-does-not-evaluate-tag-target-namespaces
  Scenario: The gate does not evaluate a tag target namespace
    Given a tag naming a namespace whose evaluation would run a suite
    And that namespace is not loaded
    When the runner resolves the tag target
    Then the target is resolved from its source on the classpath
    And the namespace is not loaded
    And its load-time side effect did not fire

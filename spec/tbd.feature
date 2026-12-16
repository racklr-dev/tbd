@covered-by tbd
Feature: tbd runs its own spec

  @covered-by tbd/run-step
  Scenario: a truthy step passes
    Given the engine is loaded
    Then a step returning truthy is reported covered

  @covered-by tbd/pending!
  Scenario: a pending step is a stub
    Then a step throwing pending is reported stubbed

  @covered-by tbd.pure/subst
  @covered-by-test tbd-test/subst-replaces
  @covered-by-test tbd-test/table-row-splits
  @covered-by-test tbd-test/examples-keyed
  @covered-by-writ tbd-spec
  Scenario Outline: example substitution
    Given I weave <n> warps
    Then the substituted value is <n>

    Examples:
      | n |
      | 1 |
      | 2 |

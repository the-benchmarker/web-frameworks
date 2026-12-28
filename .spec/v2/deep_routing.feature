@v2 @deep_routing
Feature: Deep routes with a shared prefix

  Scenario: The static path wins over the two-parameter pattern
    When I send GET "/api/v2/organizations/current/projects/active/releases/latest/builds/summary"
    Then the response status is 200
    And the response body is empty

  Scenario Outline: Read both captures from the path
    When I send GET "/api/v2/organizations/<org>/projects/active/releases/<release>/builds/summary<query>"
    Then the JSON response is:
      """
      {"org":"<expected_org>","release":"<expected_release>"}
      """

    Examples:
      | org        | release    | query                         | expected_org | expected_release |
      | 00000042   | 00000007   |                               | 00000042     | 00000007         |
      | 99999999   | 00000007   |                               | 99999999     | 00000007         |
      | 99999999   | 00000000   | ?org=12345678&release=87654321 | 99999999     | 00000000         |
      | %300000042 | 0000000%37 |                               | 00000042     | 00000007         |

  Scenario Outline: Validate both captures
    When I send GET "/api/v2/organizations/<org>/projects/active/releases/<release>/builds/summary"
    Then the response status is 400 or 404

    Examples:
      | org      | release  |
      | 0000000x | 00000007 |
      | 00000042 | 1234567  |

  Scenario Outline: Reject a partial match after a long common prefix
    When I send GET "/api/v2/organizations/<org>/projects/active/releases/<release>/builds/<suffix>"
    Then the response status is 404

    Examples:
      | org      | release  | suffix        |
      | current  | latest   | history       |
      | 00000042 | 00000007 | history       |
      | 00000042 | 00000007 | summary/extra |

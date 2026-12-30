package eu.neverblink.yaml

/** A case of the official yaml-test-suite.
  *
  * @param events
  *   the expected events. For invalid input, these are the events before the error.
  * @param json
  *   the same data as JSON, with one value for each document
  */
final case class TestSuiteCase(
    id: String,
    name: String,
    yaml: String,
    events: String,
    json: Option[String],
    isValid: Boolean,
)

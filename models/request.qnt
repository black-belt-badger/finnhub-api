module request {
  var intent: str
  var pair: List[str]

  // Represent only the query keys and the explicit empty value. Characters
  // and validation of concrete identifiers belong to the Haskell fixtures.
  pure def project(value: str): List[str] =
    if (value == "symbol") List("symbol", "SYNTH")
    else if (value == "isin") List("isin", "US0000000001")
    else if (value == "cusip") List("cusip", "000000001")
    else if (value == "empty") List("symbol", "")
    else List()

  action init = all { intent' = "omitted", pair' = List() }
  action step = {
    nondet value = Set("symbol", "isin", "cusip", "empty", "omitted").oneOf()
    all { intent' = value, pair' = project(value) }
  }
  val oneIdentifier =
    (intent == "symbol" or intent == "isin" or intent == "cusip")
      implies (pair.length() == 2 and pair[0] == intent)
  val omissionAndEmpty =
    (intent == "omitted" implies pair == List())
    and (intent == "empty" implies pair == List("symbol", ""))
}

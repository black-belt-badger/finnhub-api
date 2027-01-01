module response {
  // One supplied response per transition. JSON recognition is modeled as a
  // finite tag, so this model does not prove the byte parser.
  var status: int
  var body: str
  var result: str

  pure def classify(s: int, b: str): str =
    if (s != 200) "status"
    else if (b == "malformed") "malformed"
    else if (b == "failure") "provider"
    else if (b == "wrong-type") "shape"
    else if (b == "absent") "inconclusive"
    else "observed"

  action init = all {
    status' = 200,
    body' = "zero",
    result' = "observed",
  }

  action step = {
    nondet s = Set(200, 401, 403, 429, 503).oneOf()
    nondet b = Set("malformed", "failure", "wrong-type", "absent", "zero", "price").oneOf()
    all {
      status' = s,
      body' = b,
      result' = classify(s, b),
    }
  }

  val statusFirst = status != 200 implies result == "status"
  val providerFirst = (status == 200 and body == "failure") implies result == "provider"
  val noFalsePrice = result == "observed" implies (body == "zero" or body == "price")
  val zeroObserved = (status == 200 and body == "zero") implies result == "observed"
}

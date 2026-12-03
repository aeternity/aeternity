* Each HTTP API request no longer copies the OpenAPI validator (about 0.7 MB for
  `/v3`) into the process that serves it, which saves roughly 0.3 ms per request.

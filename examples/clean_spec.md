# Request Processing Specification

## Ingress Routing

`HttpRouter`, hereafter the gateway, receives incoming HTTP requests.
The gateway gracefully rejects malformed payloads within 5ms.
`HttpRouter` sends the payload to `PayloadCodec`. This router enforces UTF-8 schema rules.
`HttpRouter` accepts JSON, whereas `PayloadCodec` does not accept XML.

## Fault Semantics

- If you enter a nonexistent name, `HttpRouter` raises `ErrNotFound`.
- `HttpRouter` flushes `RingBuffer` by retrying requests.

## Limitations

- `PayloadCodec` does not support XML.
- `UserEndpoint` rejects unauthenticated tokens within 2ms.

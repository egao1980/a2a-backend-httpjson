# a2a-backend-httpjson

HTTP+JSON REST binding for [`a2a-protocol`](https://github.com/egao1980/a2a-protocol) (A2A 1.0).

| Method | Path |
|--------|------|
| GET | `/.well-known/agent-card.json` |
| POST | `/message:send` |
| POST | `/message:stream` (SSE) |
| GET | `/tasks`, `/tasks/{id}` |
| POST | `/tasks/{id}:cancel` |
| GET | `/extendedAgentCard` |

`A2A-Version` header is accepted; empty means `0.3`. `stream-message` uses `rpc-call-stream` (POST `/message:stream`, Accept `text/event-stream`). Push-notification methods stay refused.

```lisp
(asdf:load-system "a2a-backend-httpjson")
(a2a-backend-httpjson:make-a2a-app
 (a2a-protocol:make-a2a-agent :name "echo"))
```

Callers (0.3.0): `make-a2a-app` / `serve-a2a-httpjson` take `:authenticate`, a function of the Clack env → principal or `NIL`, called once per A2A call. The call runs as that principal (`dispatch-a2a-method :principal`, `rpc-protocol:*rpc-principal*` bound too), so a task is seen only by the caller that created it. `NIL` or no `:authenticate` = the anonymous caller (served). Clients send credentials with `make-httpjson-a2a-backend :headers` (also `make-httpjson-rpc-transport :headers`). `serve-a2a-httpjson` is exported.

Part of [cl-stack](https://github.com/egao1980/cl-stack) agent-wire ([brief](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/agent-wire.md)).

CI: canned [`cl-repository`](https://github.com/egao1980/cl-repository) (`test-system.yml` / `setup-client` + `ci`). Deps from `ghcr.io/egao1980/cl-systems`.

## Changes

- 0.3.1: needs a2a-protocol 0.8.0; lock refreshed, tests pass unchanged (#14).
- 0.3.0: `:authenticate` passes the caller to `dispatch-a2a-method` (#10); client `:headers`; `serve-a2a-httpjson` exported. Needs rpc-protocol 0.3.0.

## License

MIT

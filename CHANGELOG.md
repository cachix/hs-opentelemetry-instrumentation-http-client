# Revision history for hs-opentelemetry-instrumentation-http-client

## 1.0.0.0 -- 2026-08-17

- Sync the implementation and public API with upstream
  `hs-opentelemetry-instrumentation-http-client-1.0.0.0`.
- Add manager-level metrics, configurable header capture and request names,
  propagation-only mode, per-request combinators, and HTTP Simple adapters.
- Replace `addTracerToManagerSettings*` with `instrumentManagerSettings`.
- Reuse a single manager-level span across repeated `managerModifyRequest`
  invocations, preventing leaked contexts and detach-token mismatch warnings.

## 0.3.0.0 -- 2025-11-06

- deps: require hs-opentelemetry-api 0.3

## 0.1.0.0 -- YYYY-mm-dd

* First version. Released on an unsuspecting world.

# hs-opentelemetry-instrumentation-http-client

> [!IMPORTANT]
> This package is deprecated.
> Use the upstream [hs-opentelemetry-instrumentation-http-client](https://hackage.haskell.org/package/hs-opentelemetry-instrumentation-http-client) package instead.
> Since version 1.0.0.0, upstream supports Manager-level instrumentation through `instrumentManagerSettings` and `newTracedManager`.
> This is the feature that this fork was created for.
> To migrate, replace `addTracerToManagerSettings` with `instrumentManagerSettings httpClientInstrumentationConfig`.

Provides a hook to add OpenTelemetry tracing to an HTTP Manager.

<https://github.com/iand675/hs-opentelemetry/tree/main/instrumentation/http-client>

~~Unlike the upstream [hs-opentelemetry-instrumentation-http-client](https://github.com/iand675/hs-opentelemetry/tree/main/instrumentation/http-client),
this package does not require replacing every `Network.HTTP.Client` function with one that is wrapped with tracing.~~

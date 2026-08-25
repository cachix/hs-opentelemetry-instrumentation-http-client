{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Exception (bracket)
import Control.Monad (void)
import Data.IORef
import Data.Maybe (isNothing)
import qualified Data.Text as T
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types (hLocation, status200, status302)
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import OpenTelemetry.Attributes (lookupAttribute)
import OpenTelemetry.Attributes.Key (unkey)
import qualified OpenTelemetry.Context as Context
import OpenTelemetry.Context.ThreadLocal (attachContext, detachContext, getContext)
import OpenTelemetry.Exporter.InMemory.Span (inMemoryListExporter)
import OpenTelemetry.Instrumentation.HttpClient.Raw
import qualified OpenTelemetry.SemanticConventions as SC
import OpenTelemetry.Trace.Core
import System.Environment (setEnv)
import Test.Hspec
import UnliftIO.Async (mapConcurrently)

main :: IO ()
main = do
  setEnv "OTEL_SEMCONV_STABILITY_OPT_IN" "http"
  hspec spec

withTestSpan :: T.Text -> (Context.Context -> Span -> IO a) -> IO (ImmutableSpan, a)
withTestSpan name action = do
  (processor, ref) <- inMemoryListExporter
  tp <- createTracerProvider [processor] emptyTracerProviderOptions
  setGlobalTracerProvider tp
  let tracer = makeTracer tp "test" tracerOptions
  s <- createSpan tracer Context.empty name (defaultSpanArguments {kind = Client})
  let ctx = Context.insertSpan s Context.empty
  result <- action ctx s
  endSpan s Nothing
  _ <- shutdownTracerProvider tp Nothing
  spans <- readIORef ref
  case spans of
    (clientSpan : _) -> pure (clientSpan, result)
    [] -> error "No spans recorded"

withTestTracer :: (Tracer -> IORef [ImmutableSpan] -> IO a) -> IO a
withTestTracer action = do
  (processor, ref) <- inMemoryListExporter
  bracket
    (createTracerProvider [processor] emptyTracerProviderOptions)
    (void . (`shutdownTracerProvider` Nothing))
    $ \tp -> do
      setGlobalTracerProvider tp
      action (makeTracer tp "test" tracerOptions) ref

contextIsRestoredAfter :: Tracer -> IO a -> IO Bool
contextIsRestoredAfter tracer action = do
  parent <- createSpan tracer Context.empty "parent" defaultSpanArguments
  token <- attachContext (Context.insertSpan parent Context.empty)
  _ <- action
  detachContext token
  endSpan parent Nothing
  isNothing . Context.lookupSpan <$> getContext

testApp :: Wai.Application
testApp req respond
  | Wai.rawPathInfo req == "/redirect" =
      respond $ Wai.responseLBS status302 [(hLocation, "/ok")] ""
  | otherwise =
      respond $ Wai.responseLBS status200 [] "ok"

withTestManager :: (HTTP.Manager -> IO a) -> IO a
withTestManager action = do
  settings <- instrumentManagerSettings httpClientInstrumentationConfig HTTP.defaultManagerSettings
  bracket (HTTP.newManager settings) HTTP.closeManager action

requestAt :: Int -> String -> IO HTTP.Request
requestAt port path = HTTP.parseRequest $ "http://127.0.0.1:" <> show port <> path

spec :: Spec
spec = describe "HTTP client instrumentation" $ do
  describe "instrumentRequest" $ do
    it "sets span name to HTTP method (low cardinality)" $ do
      req <- HTTP.parseRequest "http://example.com/users/123?q=test"
      (clientSpan, _) <- withTestSpan "HTTP" $ \ctx _s -> do
        _ <- instrumentRequest httpClientInstrumentationConfig ctx req
        pure ()
      hot <- readIORef (spanHot clientSpan)
      hotName hot `shouldBe` "GET"

    it "uses requestName override when provided" $ do
      req <- HTTP.parseRequest "http://example.com/users/123"
      let conf = httpClientInstrumentationConfig {requestName = Just "custom-op"}
      (clientSpan, _) <- withTestSpan "HTTP" $ \ctx _s -> do
        _ <- instrumentRequest conf ctx req
        pure ()
      hot <- readIORef (spanHot clientSpan)
      hotName hot `shouldBe` "custom-op"

    it "sets http.request.method" $ do
      req <- HTTP.parseRequest "POST http://example.com/api/data"
      (clientSpan, _) <- withTestSpan "HTTP" $ \ctx _s -> do
        _ <- instrumentRequest httpClientInstrumentationConfig ctx req
        pure ()
      hot <- readIORef (spanHot clientSpan)
      lookupAttribute (hotAttributes hot) (unkey SC.http_request_method)
        `shouldBe` Just (AttributeValue (TextAttribute "POST"))

    it "sets url.path" $ do
      req <- HTTP.parseRequest "http://example.com/api/data"
      (clientSpan, _) <- withTestSpan "HTTP" $ \ctx _s -> do
        _ <- instrumentRequest httpClientInstrumentationConfig ctx req
        pure ()
      hot <- readIORef (spanHot clientSpan)
      lookupAttribute (hotAttributes hot) (unkey SC.url_path)
        `shouldBe` Just (AttributeValue (TextAttribute "/api/data"))

    it "sets server.address" $ do
      req <- HTTP.parseRequest "http://example.com/test"
      (clientSpan, _) <- withTestSpan "HTTP" $ \ctx _s -> do
        _ <- instrumentRequest httpClientInstrumentationConfig ctx req
        pure ()
      hot <- readIORef (spanHot clientSpan)
      lookupAttribute (hotAttributes hot) (unkey SC.server_address)
        `shouldBe` Just (AttributeValue (TextAttribute "example.com"))

    it "sets server.port" $ do
      req <- HTTP.parseRequest "http://example.com:8080/test"
      (clientSpan, _) <- withTestSpan "HTTP" $ \ctx _s -> do
        _ <- instrumentRequest httpClientInstrumentationConfig ctx req
        pure ()
      hot <- readIORef (spanHot clientSpan)
      lookupAttribute (hotAttributes hot) (unkey SC.server_port)
        `shouldBe` Just (AttributeValue (IntAttribute 8080))

    it "sets url.scheme to http" $ do
      req <- HTTP.parseRequest "http://example.com/test"
      (clientSpan, _) <- withTestSpan "HTTP" $ \ctx _s -> do
        _ <- instrumentRequest httpClientInstrumentationConfig ctx req
        pure ()
      hot <- readIORef (spanHot clientSpan)
      lookupAttribute (hotAttributes hot) (unkey SC.url_scheme)
        `shouldBe` Just (AttributeValue (TextAttribute "http"))

  describe "instrumentManagerSettings" $ do
    it "restores the parent context after a request" $
      withTestTracer $ \tracer spans ->
        Warp.testWithApplication (pure testApp) $ \port ->
          withTestManager $ \manager -> do
            req <- requestAt port "/ok"
            restored <- contextIsRestoredAfter tracer $ void $ HTTP.httpNoBody req manager
            restored `shouldBe` True
            length <$> readIORef spans `shouldReturn` 2

    it "uses one span and restores context across redirects" $
      withTestTracer $ \tracer spans ->
        Warp.testWithApplication (pure testApp) $ \port ->
          withTestManager $ \manager -> do
            req <- requestAt port "/redirect"
            restored <- contextIsRestoredAfter tracer $ void $ HTTP.httpNoBody req manager
            restored `shouldBe` True
            length <$> readIORef spans `shouldReturn` 2

    it "restores the parent context when a request fails" $
      withTestTracer $ \tracer spans ->
        withTestManager $ \manager -> do
          req <- HTTP.parseRequest "http://127.0.0.1:1"
          restored <- contextIsRestoredAfter tracer $ do
            result <- HTTP.httpNoBody req manager `shouldThrow` anyException
            pure result
          restored `shouldBe` True
          length <$> readIORef spans `shouldReturn` 2

    it "restores each thread's context under concurrency" $
      withTestTracer $ \tracer spans ->
        Warp.testWithApplication (pure testApp) $ \port ->
          withTestManager $ \manager -> do
            req <- requestAt port "/ok"
            restored <- mapConcurrently (const $ contextIsRestoredAfter tracer $ void $ HTTP.httpNoBody req manager) [1 .. 20 :: Int]
            restored `shouldBe` replicate 20 True
            length <$> readIORef spans `shouldReturn` 40

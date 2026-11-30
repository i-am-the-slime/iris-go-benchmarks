-- | The same three endpoints on go-http's bare `listenAndServe`: a function from request to
-- | response, no routing types, the JSON written by hand.
module Services.HttpStaticPlain where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (un)
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Go.Error (ErrorMessage(..), message)
import Go.Net.HTTP (Address(..), HeaderName(..), HeaderValue(..), Path(..), Request, Response, Status(..))
import Go.Net.HTTP as HTTP
import Go.OS (Arg(..), args)
import Yoga.JSON (class WriteForeign, writeJSON)

main :: Effect Unit
main = launchAff_ do
  port <- portFromArguments 8095 # liftEffect
  log ("http-static-plain on " <> show port)
  failure <- HTTP.listenAndServe (Address ("127.0.0.1:" <> show port)) (pure <<< answer)
  log (un ErrorMessage (message failure))

answer :: Request -> Response
answer request = case HTTP.path request of
  Path "/plaintext" -> HTTP.ok "Hello, World!" # contentType "text/plain; charset=utf-8"
  Path "/json" -> jsonOk { message: "Hello, World!" }
  Path "/echo" -> case HTTP.header (HeaderName "x-echo") request of
    Just (HeaderValue value) -> jsonOk { echo: value }
    Nothing -> HTTP.response (Status 400) "missing x-echo"
  _ -> HTTP.notFound
  where
  jsonOk :: forall body. WriteForeign body => body -> Response
  jsonOk body = HTTP.ok (writeJSON body) # contentType "application/json; charset=utf-8"
  contentType value = HTTP.withHeader (HeaderName "Content-Type") (HeaderValue value)

portFromArguments :: Int -> Effect Int
portFromArguments fallback = args <#> \given -> fromMaybe fallback (Array.head given >>= un Arg >>> Int.fromString)

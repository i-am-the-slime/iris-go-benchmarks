-- | The hot paths of a web framework with nothing behind them: plain text, a small JSON object,
-- | and a request header echoed back.
module Services.HttpStatic where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Maybe (fromMaybe)
import Data.Newtype (un)
import Effect (Effect)
import Effect.Class (liftEffect)
import Go.IO (launchIO_)
import Go.IO.Console (log)
import Go.OS (Arg(..), args)
import Yoga.Go.HTTP.Om (Handler, Host(..), Port(..), createServer, defaultServerOptions, handle, listen, registerAPI, respond)
import Yoga.Go.HTTP.Om.Route (GET, Route)
import Yoga.Om (ask)

type StaticAPI = { plaintext :: Plaintext, json :: Json, echo :: Echo }

type Plaintext = Route GET "plaintext" {} (ok :: { body :: String })

type Json = Route GET "json" {} (ok :: { body :: { message :: String } })

type Echo = Route GET "echo" { headers :: { "x-echo" :: String } } (ok :: { body :: { echo :: String } })

main :: Effect Unit
main = launchIO_ do
  port <- portFromArguments 8093 # liftEffect
  server <- createServer defaultServerOptions # liftEffect
  registerAPI @StaticAPI { plaintext, json, echo } server # liftEffect
  address <- listen { host: Host "127.0.0.1", port: Port port } server
  log ("http-static on " <> show (un Port address.port))

plaintext :: Handler Plaintext ()
plaintext = handle (respond @"ok" "Hello, World!")

json :: Handler Json ()
json = handle (respond @"ok" { message: "Hello, World!" })

echo :: Handler Echo ()
echo = handle do
  { headers } <- ask
  respond @"ok" { echo: headers."x-echo" }

portFromArguments :: Int -> Effect Int
portFromArguments fallback = args <#> \given -> fromMaybe fallback (Array.head given >>= un Arg >>> Int.fromString)

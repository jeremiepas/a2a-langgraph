-- Source: the Agent2Agent (A2A) specification 1.0.1 of a2a-spec/, from
-- a2a-spec/a2a.proto and a2a-spec/specification.md.
-- Licensed under the MIT License; see LICENSE.
--
-- | The WAI server of the Agent2Agent (A2A) protocol.
module Network.A2A.Server
  ( -- * Configuration
    ServerConfig (..)

    -- * The agent handler
  , AgentHandler (..)
  , AgentJob (..)
  , AgentOutcome (..)

    -- * The server
  , Server
  , newServer
  , serverApplication
  ) where

import Data.Aeson (encode)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BC
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime)
import Network.A2A.TaskStore (TaskStore)
import Network.A2A.Types
  ( AgentCard (..)
  , Message
  , SendMessageConfiguration
  , StreamResponse
  , Task
  )
import Network.HTTP.Types
  ( hCacheControl
  , hContentType
  , hETag
  , hIfNoneMatch
  , methodGet
  , methodPost
  , status200
  , status304
  , status404
  , status405
  )
import Network.Wai
  ( Application
  , rawPathInfo
  , requestHeaders
  , requestMethod
  , responseLBS
  )

-- | What a server needs to answer: the card it publishes, the handler it runs, the store it owns and
-- the paths and bounds it answers within.
data ServerConfig = ServerConfig
  { serverCard :: AgentCard
  -- ^ The agent card served at @\/.well-known\/agent-card.json@.
  , serverHandler :: AgentHandler
  -- ^ The handler called once per incoming message.
  , serverStore :: TaskStore
  -- ^ The store that holds the tasks of the server.
  , serverRpcPath :: Text
  -- ^ The path of the JSON-RPC endpoint, for example @\/rpc@.
  , serverMaxRequestBytes :: Int
  -- ^ The largest request body the server reads; 1 048 576 bytes by default.
  , serverClock :: IO UTCTime
  -- ^ The clock the server reads for status timestamps.
  , serverNewId :: IO Text
  -- ^ How the server makes a task, context or message identifier.
  , serverCardMaxAge :: Int
  -- ^ The @max-age@ of the card in @Cache-Control@, in seconds; 3600 by default.
  }

-- | The agent a server runs: a function from a job to the outcome it reached. The server calls it once
-- per incoming message, in a thread of its own.
data AgentHandler = AgentHandler
  { agentHandle :: AgentJob -> IO AgentOutcome
  -- ^ Handle one message of one task.
  }

-- | One run of the agent: the task and message it handles, the configuration of the request, a way to
-- publish events and a way to observe a cancellation.
data AgentJob = AgentJob
  { jobTask :: Task
  -- ^ The task the message belongs to, as the server has it when the run starts.
  , jobMessage :: Message
  -- ^ The message that started the run.
  , jobConfiguration :: Maybe SendMessageConfiguration
  -- ^ The configuration of the request, or 'Nothing' when it named none.
  , jobEmit :: StreamResponse -> IO ()
  -- ^ Publish a status update or an artifact update to the task and its subscribers.
  , jobCancelled :: IO Bool
  -- ^ Whether the task has been canceled; a handler that honours it ends promptly.
  }

-- | What the handler did with a message. The server turns the outcome into a state and a history: a
-- direct message is answered without a task, and every other outcome ends the run.
data AgentOutcome
  = -- | Answer with a message and create no task.
    OutcomeMessage Message
  | -- | Finish the task, with an optional final message.
    OutcomeCompleted (Maybe Message)
  | -- | Wait for the caller to provide input, with the message that asks for it.
    OutcomeInputRequired Message
  | -- | Wait for the caller to authenticate, with the message that asks for it.
    OutcomeAuthRequired Message
  | -- | Fail the task, with the message that explains why.
    OutcomeFailed Message
  | -- | Reject the task, with the message that explains why.
    OutcomeRejected Message

-- | A server ready to answer requests.
data Server = Server
  { serverConfig :: ServerConfig
  -- ^ The configuration the server was built from.
  }

-- | Build a server from its configuration.
newServer :: ServerConfig -> IO Server
newServer config = pure (Server {serverConfig = config})

-- | The WAI application of a server: the card route, the JSON-RPC path and the refusals of everything
-- else.
serverApplication :: Server -> Application
serverApplication server request respond
  | rawPathInfo request == cardPath = respond cardResponse
  | rawPathInfo request == rpcPath = respond rpcResponse
  | otherwise = respond (responseLBS status404 [] "")
  where
    config = serverConfig server
    card = serverCard config
    cardPath = "/.well-known/agent-card.json"
    rpcPath = encodeUtf8 (serverRpcPath config)
    etag = quote (encodeUtf8 (cardVersion card))
    cacheControl = "max-age=" <> BC.pack (show (serverCardMaxAge config))

    cardResponse
      | requestMethod request /= methodGet = responseLBS status405 [] ""
      | conditional = responseLBS status304 [etagHeader, cacheHeader] ""
      | otherwise =
          responseLBS
            status200
            (contentTypeHeader : etagHeader : cacheHeader : [])
            (encode card)

    conditional = case lookup hIfNoneMatch (requestHeaders request) of
      Nothing -> False
      Just received -> matches etag received

    etagHeader = (hETag, etag)
    cacheHeader = (hCacheControl, cacheControl)
    contentTypeHeader = (hContentType, "application/json")

    rpcResponse
      | requestMethod request == methodPost = responseLBS status404 [] ""
      | otherwise = responseLBS status405 [] ""

-- | A quoted entity tag, as the @ETag@ header carries it.
quote :: ByteString -> ByteString
quote value = "\"" <> value <> "\""

-- | Whether an @If-None-Match@ header names the entity tag, either alone, in a comma-separated list
-- or by the wildcard @*@.
matches :: ByteString -> ByteString -> Bool
matches etag received =
  BC.strip received == "*" || etag `elem` map BC.strip (BC.split ',' received)

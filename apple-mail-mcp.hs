#!/usr/bin/env cabal
{- cabal:
build-depends: base, aeson, bytestring, text, process, containers
-}

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main where

import Control.Exception (SomeException, try)
import Data.Aeson
import Data.Aeson.Key (fromText)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Exit (exitSuccess)
import System.IO (BufferMode (..), hFlush, hSetBuffering, isEOF, stderr, stdin, stdout)
import System.Process (readProcessWithExitCode)

-- ---------------------------------------------------------------------------
-- JSON-RPC types
-- ---------------------------------------------------------------------------

data JsonRpcRequest = JsonRpcRequest
  { rpcId :: Maybe Value
  , rpcMethod :: T.Text
  , rpcParams :: Maybe Value
  }

instance FromJSON JsonRpcRequest where
  parseJSON = withObject "JsonRpcRequest" $ \o ->
    JsonRpcRequest
      <$> o .:? "id"
      <*> o .: "method"
      <*> o .:? "params"

data JsonRpcResponse = JsonRpcResponse
  { respId :: Value
  , respResult :: Maybe Value
  , respError :: Maybe Value
  }

encodeResponse :: JsonRpcResponse -> Value
encodeResponse JsonRpcResponse{..} =
  object $
    [ "jsonrpc" .= ("2.0" :: T.Text)
    , "id" .= respId
    ]
      ++ maybe [] (\r -> ["result" .= r]) respResult
      ++ maybe [] (\e -> ["error" .= e]) respError

okResponse :: Value -> Value -> Value
okResponse rid result = encodeResponse $ JsonRpcResponse rid (Just result) Nothing

errResponse :: Value -> Int -> T.Text -> Value
errResponse rid code msg =
  encodeResponse $
    JsonRpcResponse
      rid
      Nothing
      (Just $ object ["code" .= code, "message" .= msg])

-- ---------------------------------------------------------------------------
-- MCP Protocol handlers
-- ---------------------------------------------------------------------------

handleInitialize :: Value -> Value
handleInitialize rid =
  okResponse rid $
    object
      [ "protocolVersion" .= ("2024-11-05" :: T.Text)
      , "capabilities" .= object ["tools" .= object []]
      , "serverInfo"
          .= object
            [ "name" .= ("apple-mail" :: T.Text)
            , "version" .= ("1.0.0" :: T.Text)
            ]
      ]

handleToolsList :: Value -> Value
handleToolsList rid =
  okResponse rid $
    object
      [ "tools"
          .= [ object
                [ "name" .= ("mail" :: T.Text)
                , "description" .= ("Interact with Apple Mail. Operations: accounts, mailboxes, unread, latest, search, send" :: T.Text)
                , "inputSchema"
                    .= object
                      [ "type" .= ("object" :: T.Text)
                      , "properties"
                          .= object
                            [ "operation"
                                .= object
                                  [ "type" .= ("string" :: T.Text)
                                  , "description" .= ("Operation: accounts, mailboxes, unread, latest, search, send" :: T.Text)
                                  , "enum" .= (["accounts", "mailboxes", "unread", "latest", "search", "send"] :: [T.Text])
                                  ]
                            , "account"
                                .= object
                                  [ "type" .= ("string" :: T.Text)
                                  , "description" .= ("Account name (optional)" :: T.Text)
                                  ]
                            , "mailbox"
                                .= object
                                  [ "type" .= ("string" :: T.Text)
                                  , "description" .= ("Mailbox name (optional, for unread)" :: T.Text)
                                  ]
                            , "limit"
                                .= object
                                  [ "type" .= ("number" :: T.Text)
                                  , "description" .= ("Max results (default 10)" :: T.Text)
                                  ]
                            , "searchTerm"
                                .= object
                                  [ "type" .= ("string" :: T.Text)
                                  , "description" .= ("Search term (for search operation)" :: T.Text)
                                  ]
                            , "to"
                                .= object
                                  [ "type" .= ("string" :: T.Text)
                                  , "description" .= ("Recipient email (for send)" :: T.Text)
                                  ]
                            , "subject"
                                .= object
                                  [ "type" .= ("string" :: T.Text)
                                  , "description" .= ("Email subject (for send)" :: T.Text)
                                  ]
                            , "body"
                                .= object
                                  [ "type" .= ("string" :: T.Text)
                                  , "description" .= ("Email body (for send)" :: T.Text)
                                  ]
                            , "cc"
                                .= object
                                  [ "type" .= ("string" :: T.Text)
                                  , "description" .= ("CC recipient (for send, optional)" :: T.Text)
                                  ]
                            , "bcc"
                                .= object
                                  [ "type" .= ("string" :: T.Text)
                                  , "description" .= ("BCC recipient (for send, optional)" :: T.Text)
                                  ]
                            ]
                      , "required" .= (["operation"] :: [T.Text])
                      ]
                ]
             ]
      ]

-- ---------------------------------------------------------------------------
-- Tool dispatch
-- ---------------------------------------------------------------------------

handleToolsCall :: Value -> Value -> IO Value
handleToolsCall rid params = do
  let mName = params |> "name" >>= asText
      mArgs = params |> "arguments"
  case mName of
    Just "mail" -> do
      let args = fromMaybe (Object KM.empty) mArgs
          mOp = args |> "operation" >>= asText
      case mOp of
        Just "accounts" -> toolResult rid =<< mailAccounts
        Just "mailboxes" -> toolResult rid =<< mailMailboxes (args |> "account" >>= asText)
        Just "unread" ->
          toolResult rid
            =<< mailUnread
              (args |> "account" >>= asText)
              (args |> "mailbox" >>= asText)
              (getLimit args)
        Just "latest" ->
          toolResult rid
            =<< mailLatest
              (args |> "account" >>= asText)
              (getLimit args)
        Just "search" -> do
          let mTerm = args |> "searchTerm" >>= asText
          case mTerm of
            Nothing -> pure $ toolError rid "searchTerm is required for search operation"
            Just term ->
              toolResult rid
                =<< mailSearch
                  term
                  (args |> "account" >>= asText)
                  (getLimit args)
        Just "send" -> do
          let mTo = args |> "to" >>= asText
              mSubj = args |> "subject" >>= asText
              mBody = args |> "body" >>= asText
          case (mTo, mSubj, mBody) of
            (Just to_, Just subj, Just body_) ->
              toolResult rid
                =<< mailSend
                  to_
                  subj
                  body_
                  (args |> "cc" >>= asText)
                  (args |> "bcc" >>= asText)
            _ -> pure $ toolError rid "to, subject, and body are required for send operation"
        Just op -> pure $ toolError rid $ "Unknown operation: " <> op
        Nothing -> pure $ toolError rid "operation parameter is required"
    _ -> pure $ toolError rid "Unknown tool"

toolResult :: Value -> T.Text -> IO Value
toolResult rid txt =
  pure $
    okResponse rid $
      object
        [ "content"
            .= [ object
                  [ "type" .= ("text" :: T.Text)
                  , "text" .= txt
                  ]
               ]
        ]

toolError :: Value -> T.Text -> Value
toolError rid msg =
  okResponse rid $
    object
      [ "content"
          .= [ object
                [ "type" .= ("text" :: T.Text)
                , "text" .= ("Error: " <> msg)
                ]
             ]
      , "isError" .= True
      ]

-- ---------------------------------------------------------------------------
-- JSON helpers
-- ---------------------------------------------------------------------------

(|>) :: Value -> T.Text -> Maybe Value
(|>) (Object o) k = KM.lookup (fromText k) o
(|>) _ _ = Nothing

asText :: Value -> Maybe T.Text
asText (String t) = Just t
asText _ = Nothing

asNumber :: Value -> Maybe Int
asNumber (Number n) = Just (round n)
asNumber _ = Nothing

getLimit :: Value -> Int
getLimit args = fromMaybe 10 (args |> "limit" >>= asNumber)

-- ---------------------------------------------------------------------------
-- osascript execution
-- ---------------------------------------------------------------------------

runOsascript :: String -> IO (Either T.Text T.Text)
runOsascript script = do
  result <- try $ readProcessWithExitCode "osascript" ["-e", script] ""
  case result of
    Left (e :: SomeException) -> pure $ Left $ T.pack $ show e
    Right (_, out, err) ->
      let output = T.strip $ T.pack out
      in if T.null output && not (null err)
          then pure $ Left $ T.pack err
          else pure $ Right output

-- ---------------------------------------------------------------------------
-- Mail operations
-- ---------------------------------------------------------------------------

mailAccounts :: IO T.Text
mailAccounts = do
  result <- runOsascript $ unlines
    [ "tell application \"Mail\""
    , "  try"
    , "    return name of every account"
    , "  on error"
    , "    return \"\""
    , "  end try"
    , "end tell"
    ]
  case result of
    Left e -> pure $ "Error getting accounts: " <> e
    Right out -> pure out

mailMailboxes :: Maybe T.Text -> IO T.Text
mailMailboxes Nothing = do
  result <- runOsascript $ unlines
    [ "tell application \"Mail\""
    , "  try"
    , "    return name of every mailbox"
    , "  on error"
    , "    return \"\""
    , "  end try"
    , "end tell"
    ]
  case result of
    Left e -> pure $ "Error getting mailboxes: " <> e
    Right out -> pure out
mailMailboxes (Just account) = do
  result <- runOsascript $ unlines
    [ "tell application \"Mail\""
    , "  set acct to first account whose name is " ++ show (T.unpack account)
    , "  set mboxes to every mailbox of acct"
    , "  set output to \"\""
    , "  repeat with mb in mboxes"
    , "    set output to output & (name of mb) & \", \""
    , "  end repeat"
    , "  return output"
    , "end tell"
    ]
  case result of
    Left e -> pure $ "Error getting mailboxes: " <> e
    Right out -> pure out

mailUnread :: Maybe T.Text -> Maybe T.Text -> Int -> IO T.Text
mailUnread mAccount mMailbox limit_ = do
  let accountFilter = case mAccount of
        Just acct ->
          "    set targetAccounts to {first account whose name is " ++ show (T.unpack acct) ++ "}"
        Nothing ->
          "    set targetAccounts to every account"
      mbLine = case mMailbox of
        Just mb ->
          "        set acctMailboxes to {mailbox " ++ show (T.unpack mb) ++ " of acct}"
        Nothing ->
          "        set acctMailboxes to every mailbox of acct"
      lim = show limit_
  result <- runOsascript $ unlines
    [ "tell application \"Mail\""
    , "  set output to \"\""
    , "  set emailCount to 0"
    , "  try"
    , accountFilter
    , ""
    , "    repeat with acct in targetAccounts"
    , mbLine
    , ""
    , "      repeat with mb in acctMailboxes"
    , "        try"
    , "          set unreadMessages to (messages of mb whose read status is false)"
    , "          if (count of unreadMessages) > 0 then"
    , "            set msgLimit to " ++ lim
    , "            if (count of unreadMessages) < msgLimit then"
    , "              set msgLimit to (count of unreadMessages)"
    , "            end if"
    , ""
    , "            repeat with i from 1 to msgLimit"
    , "              if emailCount >= " ++ lim ++ " then exit repeat"
    , "              try"
    , "                set currentMsg to item i of unreadMessages"
    , "                set msgContent to \"[Content not available]\""
    , "                try"
    , "                  set fullContent to content of currentMsg"
    , "                  if length of fullContent > 500 then"
    , "                    set msgContent to (text 1 thru 500 of fullContent) & \"...\""
    , "                  else"
    , "                    set msgContent to fullContent"
    , "                  end if"
    , "                end try"
    , ""
    , "                if emailCount > 0 then set output to output & \"###EMAILSEP###\""
    , "                set output to output & \"SUBJECT:\" & (subject of currentMsg) & \"|||SENDER:\" & (sender of currentMsg) & \"|||DATE:\" & ((date sent of currentMsg) as string) & \"|||MAILBOX:\" & (name of mb) & \"|||READ:false|||CONTENT:\" & msgContent"
    , "                set emailCount to emailCount + 1"
    , "              end try"
    , "            end repeat"
    , "          end if"
    , ""
    , "          if emailCount >= " ++ lim ++ " then exit repeat"
    , "        on error"
    , "        end try"
    , "      end repeat"
    , ""
    , "      if emailCount >= " ++ lim ++ " then exit repeat"
    , "    end repeat"
    , "  on error errMsg"
    , "    return \"Error: \" & errMsg"
    , "  end try"
    , ""
    , "  return output"
    , "end tell"
    ]
  case result of
    Left e -> pure $ "Error getting unread: " <> e
    Right out ->
      if T.null out
        then pure "No unread emails found."
        else pure $ formatEmails out

mailLatest :: Maybe T.Text -> Int -> IO T.Text
mailLatest mAccount limit_ = do
  let accountFilter = case mAccount of
        Just acct ->
          "    set targetAccounts to {first account whose name is " ++ show (T.unpack acct) ++ "}"
        Nothing ->
          "    set targetAccounts to every account"
      lim = show limit_
  result <- runOsascript $ unlines
    [ "tell application \"Mail\""
    , "  set output to \"\""
    , "  set emailCount to 0"
    , "  try"
    , accountFilter
    , ""
    , "    repeat with acct in targetAccounts"
    , "      set acctMailboxes to every mailbox of acct"
    , ""
    , "      repeat with mb in acctMailboxes"
    , "        try"
    , "          set messagesList to (messages of mb)"
    , "          set msgLimit to " ++ lim
    , "          if (count of messagesList) < msgLimit then"
    , "            set msgLimit to (count of messagesList)"
    , "          end if"
    , ""
    , "          repeat with i from 1 to msgLimit"
    , "            if emailCount >= " ++ lim ++ " then exit repeat"
    , "            try"
    , "              set currentMsg to item i of messagesList"
    , "              set msgContent to \"[Content not available]\""
    , "              try"
    , "                set fullContent to content of currentMsg"
    , "                if length of fullContent > 500 then"
    , "                  set msgContent to (text 1 thru 500 of fullContent) & \"...\""
    , "                else"
    , "                  set msgContent to fullContent"
    , "                end if"
    , "              end try"
    , ""
    , "              set msgRead to \"true\""
    , "              if read status of currentMsg is false then set msgRead to \"false\""
    , ""
    , "              if emailCount > 0 then set output to output & \"###EMAILSEP###\""
    , "              set output to output & \"SUBJECT:\" & (subject of currentMsg) & \"|||SENDER:\" & (sender of currentMsg) & \"|||DATE:\" & ((date sent of currentMsg) as string) & \"|||MAILBOX:\" & (name of mb) & \"|||READ:\" & msgRead & \"|||CONTENT:\" & msgContent"
    , "              set emailCount to emailCount + 1"
    , "            on error"
    , "            end try"
    , "          end repeat"
    , ""
    , "          if emailCount >= " ++ lim ++ " then exit repeat"
    , "        on error"
    , "        end try"
    , "      end repeat"
    , ""
    , "      if emailCount >= " ++ lim ++ " then exit repeat"
    , "    end repeat"
    , "  on error errMsg"
    , "    return \"Error: \" & errMsg"
    , "  end try"
    , ""
    , "  return output"
    , "end tell"
    ]
  case result of
    Left e -> pure $ "Error getting latest: " <> e
    Right out ->
      if T.null out
        then pure "No emails found."
        else pure $ formatEmails out

mailSearch :: T.Text -> Maybe T.Text -> Int -> IO T.Text
mailSearch searchTerm mAccount limit_ = do
  let term = T.toLower searchTerm
      accountFilter = case mAccount of
        Just acct ->
          "    set targetAccounts to {first account whose name is " ++ show (T.unpack acct) ++ "}"
        Nothing ->
          "    set targetAccounts to every account"
      lim = show limit_
  result <- runOsascript $ unlines
    [ "tell application \"Mail\""
    , "  set output to \"\""
    , "  set emailCount to 0"
    , "  set searchTerm to " ++ show (T.unpack term)
    , "  try"
    , accountFilter
    , ""
    , "    repeat with acct in targetAccounts"
    , "      set acctMailboxes to every mailbox of acct"
    , ""
    , "      repeat with mb in acctMailboxes"
    , "        try"
    , "          set messagesList to (messages of mb)"
    , "          set msgLimit to (count of messagesList)"
    , "          if msgLimit > 200 then set msgLimit to 200"
    , ""
    , "          repeat with i from 1 to msgLimit"
    , "            if emailCount >= " ++ lim ++ " then exit repeat"
    , "            try"
    , "              set currentMsg to item i of messagesList"
    , "              set msgSubject to subject of currentMsg"
    , ""
    , "              set matched to false"
    , "              if msgSubject contains searchTerm then set matched to true"
    , "              if matched is false then"
    , "                try"
    , "                  if (content of currentMsg) contains searchTerm then set matched to true"
    , "                end try"
    , "              end if"
    , ""
    , "              if matched then"
    , "                set msgContent to \"[Content not available]\""
    , "                try"
    , "                  set fullContent to content of currentMsg"
    , "                  if length of fullContent > 500 then"
    , "                    set msgContent to (text 1 thru 500 of fullContent) & \"...\""
    , "                  else"
    , "                    set msgContent to fullContent"
    , "                  end if"
    , "                end try"
    , ""
    , "                set msgRead to \"true\""
    , "                if read status of currentMsg is false then set msgRead to \"false\""
    , ""
    , "                if emailCount > 0 then set output to output & \"###EMAILSEP###\""
    , "                set output to output & \"SUBJECT:\" & msgSubject & \"|||SENDER:\" & (sender of currentMsg) & \"|||DATE:\" & ((date sent of currentMsg) as string) & \"|||MAILBOX:\" & (name of mb) & \"|||READ:\" & msgRead & \"|||CONTENT:\" & msgContent"
    , "                set emailCount to emailCount + 1"
    , "              end if"
    , "            on error"
    , "            end try"
    , "          end repeat"
    , ""
    , "          if emailCount >= " ++ lim ++ " then exit repeat"
    , "        on error"
    , "        end try"
    , "      end repeat"
    , ""
    , "      if emailCount >= " ++ lim ++ " then exit repeat"
    , "    end repeat"
    , "  on error errMsg"
    , "    return \"Error: \" & errMsg"
    , "  end try"
    , ""
    , "  return output"
    , "end tell"
    ]
  case result of
    Left e -> pure $ "Error searching: " <> e
    Right out ->
      if T.null out
        then pure $ "No emails found matching: " <> searchTerm
        else pure $ formatEmails out

mailSend :: T.Text -> T.Text -> T.Text -> Maybe T.Text -> Maybe T.Text -> IO T.Text
mailSend to_ subject_ body_ mCc mBcc = do
  -- Write body to temp file to preserve formatting and avoid escaping issues
  let tmpFile = "/tmp/apple-mail-mcp-body.txt"
  TIO.writeFile tmpFile body_
  let ccLine = case mCc of
        Just cc -> "      make new cc recipient with properties {address:" ++ show (T.unpack cc) ++ "}\n"
        Nothing -> ""
      bccLine = case mBcc of
        Just bcc -> "      make new bcc recipient with properties {address:" ++ show (T.unpack bcc) ++ "}\n"
        Nothing -> ""
  result <- runOsascript $ unlines
    [ "tell application \"Mail\""
    , "  activate"
    , "  set emailBody to read file POSIX file \"/tmp/apple-mail-mcp-body.txt\" as «class utf8»"
    , "  set newMessage to make new outgoing message with properties {subject:" ++ show (T.unpack subject_) ++ ", content:emailBody, visible:true}"
    , "  tell newMessage"
    , "    make new to recipient with properties {address:" ++ show (T.unpack to_) ++ "}"
    ] ++ ccLine ++ bccLine ++ unlines
    [ "  end tell"
    , "  send newMessage"
    , "  return \"Email sent successfully to " ++ T.unpack to_ ++ "\""
    , "end tell"
    ]
  case result of
    Left e -> pure $ "Error sending email: " <> e
    Right out -> pure out

-- ---------------------------------------------------------------------------
-- Email formatting
-- ---------------------------------------------------------------------------

formatEmails :: T.Text -> T.Text
formatEmails raw =
  let emails = T.splitOn "###EMAILSEP###" raw
      formatted = map formatSingleEmail emails
  in T.intercalate "\n---\n" formatted

formatSingleEmail :: T.Text -> T.Text
formatSingleEmail raw =
  let fields = T.splitOn "|||" raw
      parsed = map parseField fields
  in T.intercalate "\n" [k <> ": " <> v | (k, v) <- parsed, not (T.null v)]

parseField :: T.Text -> (T.Text, T.Text)
parseField field =
  case T.breakOn ":" field of
    (key, val)
      | T.null val -> (field, "")
      | otherwise -> (key, T.drop 1 val)

-- ---------------------------------------------------------------------------
-- Main loop: read JSON-RPC lines from stdin, dispatch, write responses
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdin LineBuffering
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  loop

loop :: IO ()
loop = do
  eof <- isEOF
  if eof
    then exitSuccess
    else do
      line <- BL8.pack <$> getLine
      if BL8.null (BL8.dropWhile (== ' ') line)
        then loop
        else case eitherDecode line of
          Left _ -> loop -- Ignore malformed input
          Right req -> do
            resp <- dispatch req
            case resp of
              Null -> loop -- Notifications don't get a response
              _ -> do
                BL8.putStrLn (encode resp)
                hFlush stdout
                loop

dispatch :: JsonRpcRequest -> IO Value
dispatch JsonRpcRequest{..} = case rpcMethod of
  "initialize" -> pure $ handleInitialize (fromMaybe Null rpcId)
  "notifications/initialized" -> pure Null
  "tools/list" -> pure $ handleToolsList (fromMaybe Null rpcId)
  "tools/call" -> handleToolsCall (fromMaybe Null rpcId) (fromMaybe (Object KM.empty) rpcParams)
  m
    | "notifications/" `T.isPrefixOf` m -> pure Null -- Ignore all notifications
    | otherwise -> pure $ errResponse (fromMaybe Null rpcId) (-32601) ("Method not found: " <> m)

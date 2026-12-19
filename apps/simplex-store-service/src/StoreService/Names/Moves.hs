{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A name's move from its owner to a recipient, signed by both, relayed as three transactions in order through the registrar key's sender and followed to its outcome.
module StoreService.Names.Moves
  ( Moves,
    newMoves,
    readMoveToSign,
    relayMove,
    runMoves,
    movesRound,
  )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM
import Control.Exception (bracket_, finally)
import Control.Logger.Simple (logError, logNote, logWarn)
import Control.Monad (forM_, forever, unless, void)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Aeson as J
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LB
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Simplex.Chat.Names.Abi (Hex32 (..))
import Simplex.Chat.Names.Registration (TermsAcceptance (..), approveNameDigest, approveWithSigCalldata, claimAcceptCalldata, claimAcceptanceDigest, claimNameDigest, claimTermsKind, claimWithSigCalldata, policyDomain, registrarDomain)
import Simplex.Chat.Names.Service (ChainIntent (..), MoveToSign (..), NameMove (..), NameMoveStage (..), NameMoveView (..), NameRefusal (..))
import Simplex.Messaging.Agent.Store.Common (DBStore, withTransaction)
import qualified Simplex.Messaging.Agent.Store.DB as DB
import Simplex.Messaging.Crypto (sha256Hash)
import Simplex.Messaging.Encoding.String (TextEncoding (..))
import Simplex.Messaging.Eth.Address (Address, recoverAddress)
import Simplex.Messaging.SimplexName (LabelHash (..))
import Simplex.Messaging.SystemTime (RoundedSystemTime (..))
import Simplex.Messaging.Util (catchOwn', tshow)
import StoreService.Names.Chain
import StoreService.Names.Community (currentAcceptance)
import StoreService.Names.Contracts (Contracts (ctChain), communityName, nameOffer, namePolicy, ownerOfToken, registrarNonce)
import StoreService.Names.Revert (RevertName (..), revertName)
import StoreService.Names.Sender (SendError (..), Sender, submitTransaction)
import StoreService.Names.Store

data Moves = Moves
  { mvStore :: DBStore,
    mvContracts :: Contracts,
    mvSender :: Sender,
    mvNow :: IO UTCTime,
    -- | the moves a request or the lane is sending or following, so no step is sent twice
    mvClaimed :: TVar (Set MoveId)
  }

movesInterval :: Int
movesInterval = 4000000

-- | Seconds a move's deadline must leave past the latest block, as a record edit's must ('Records.editDeadlineMargin'):
-- its three intents are sent one after another, each mined before the next.
moveDeadlineMargin :: Word
moveDeadlineMargin = 1800

newMoves :: DBStore -> Contracts -> Sender -> IO UTCTime -> IO Moves
newMoves mvStore mvContracts mvSender mvNow = do
  mvClaimed <- newTVarIO S.empty
  pure Moves {mvStore, mvContracts, mvSender, mvNow, mvClaimed}

-- | What the three intents sign, read at the latest block: the offer the release makes is the next one.
readMoveToSign :: Moves -> LabelHash -> Address -> Address -> IO (Either ChainError MoveToSign)
readMoveToSign Moves {mvContracts = ct} lh from to = runExceptT $ do
  fromNonce <- ExceptT $ registrarNonce ct from
  toNonce <- ExceptT $ registrarNonce ct to
  offer <- (+ 1) <$> ExceptT (nameOffer ct lh)
  acceptance <- ExceptT $ currentAcceptance ct lh to
  pure MoveToSign {fromNonce, toNonce, offer, acceptance}

-- | An identical repeat is answered from its row, before any chain read; a new move is checked, stored and its release sent.
relayMove :: Moves -> NameMove -> IO (Either NameRefusal NameMoveView)
relayMove mv move =
  withStore mv (`getNameMoveByBody` bodyHash) >>= \case
    Just row -> pure $ Right $ moveView row
    Nothing -> newMove mv move bodyHash
  where
    bodyHash = Hex32 $ sha256Hash $ LB.toStrict $ J.encode move

newMove :: Moves -> NameMove -> BodyHash -> IO (Either NameRefusal NameMoveView)
newMove mv move bodyHash =
  moveRefusal mv move >>= \case
    Left e -> Left NRProviderUnavailable <$ logWarn ("names moves: a move's chain checks failed: " <> tshow e)
    Right (Just reason) -> Left NRBadRequest <$ logNote ("names moves: a move refused: " <> reason)
    Right Nothing -> do
      now <- mvNow mv
      withStore mv (\db -> insertNameMove db move bodyHash now) >>= \case
        Nothing -> maybe (Left NRProviderUnavailable) (Right . moveView) <$> withStore mv (`getNameMoveByBody` bodyHash)
        Just moveId ->
          withHeld mv moveId $
            sendStep mv moveId move MSRelease >>= \case
              Right () -> pure $ Right NameMoveView {stage = NMSReleased, tx = Nothing}
              Left e -> do
                withStore mv (`deleteUnsentMove` moveId)
                case e of
                  SEChain (ChainReverted name) -> pure $ Right NameMoveView {stage = NMSRefused {reason = refusedText MSRelease $ revertName name}, tx = Nothing}
                  _ -> Left NRProviderUnavailable <$ logWarn ("names moves: move " <> tshow moveId <> " not sent: " <> tshow e)

-- | Nothing when the release is signed by the owner, the acceptance and the claim by the recipient, the owner holds the name,
-- and the deadline is more than 'moveDeadlineMargin' past the latest block.
moveRefusal :: Moves -> NameMove -> IO (Either ChainError (Maybe Text))
moveRefusal Moves {mvContracts = ct} NameMove {labelHash = Hex32 lh, from, to, offer, deadline, release = ChainIntent {nonce = releaseNonce, signature = releaseSig}, acceptance = TermsAcceptance {termsHash, nonce = acceptNonce, signature = acceptSig}, claim = ChainIntent {nonce = claimNonce, signature = claimSig}} = runExceptT $ do
  Block {blockTimestamp} <- ExceptT $ latestBlock chain
  community <- ExceptT $ communityName ct name
  policy <- ExceptT $ namePolicy ct
  releaseSigner <- liftIO $ signer releaseSig $ approveNameDigest registrar from to name releaseNonce deadline
  acceptSigner <- liftIO $ signer acceptSig $ claimAcceptanceDigest (policyDomain chainId policy) (claimTermsKind community) name from offer termsHash acceptNonce deadline
  claimSigner <- liftIO $ signer claimSig $ claimNameDigest registrar from to name offer claimNonce deadline
  owner <- ExceptT $ ownerOfToken ct Latest name
  pure $
    if
      | releaseSigner /= Just from || acceptSigner /= Just to || claimSigner /= Just to -> Just "the intents are not signed by the owner and the recipient"
      | owner /= Just from -> Just "the owner does not hold the name"
      | roundedSeconds deadline <= roundedSeconds blockTimestamp + fromIntegral moveDeadlineMargin -> Just "the deadline is too close to the latest block"
      | otherwise -> Nothing
  where
    name = LabelHash lh
    chain = ctChain ct
    ChainConfig {cChainId = chainId, cBaseRegistrar} = ccConfig chain
    registrar = registrarDomain chainId cBaseRegistrar
    signer sig digest = either (const Nothing) Just <$> recoverAddress sig digest

moveView :: NameMoveRow -> NameMoveView
moveView NameMoveRow {nmStep, nmState} = case nmState of
  MVPending -> NameMoveView {stage = if nmStep == MSRelease then NMSReleased else NMSMoving, tx = Nothing}
  MVSettled (MOMoved tx) -> NameMoveView {stage = NMSMoved, tx = Just tx}
  MVSettled (MOReverted step name) -> NameMoveView {stage = NMSRefused {reason = refusedText step name}, tx = Nothing}

refusedText :: MoveStep -> Maybe RevertName -> Text
refusedText step name = textEncode step <> maybe "" ((": " <>) . textEncode) name

-- | The contract and the calldata of the step's intent; the acceptance goes to the name policy for the name's kind of terms.
stepCall :: Moves -> NameMove -> MoveStep -> IO (Either ChainError (Address, ByteString))
stepCall Moves {mvContracts = ct} NameMove {labelHash = Hex32 lh, from, to, offer, deadline, release, acceptance, claim} = \case
  MSRelease
    | ChainIntent {nonce, signature} <- release -> pure $ Right (registrar, approveWithSigCalldata from to name nonce deadline signature)
  MSAccept -> runExceptT $ do
    community <- ExceptT $ communityName ct name
    policy <- ExceptT $ namePolicy ct
    pure (policy, claimAcceptCalldata (claimTermsKind community) name from offer to deadline acceptance)
  MSClaim
    | ChainIntent {nonce, signature} <- claim -> pure $ Right (registrar, claimWithSigCalldata from to name offer nonce deadline signature)
  where
    name = LabelHash lh
    registrar = cBaseRegistrar $ ccConfig $ ctChain ct

-- | Left when nothing was sent: the dry run reverted or the chain failed.
sendStep :: Moves -> MoveId -> NameMove -> MoveStep -> IO (Either SendError ())
sendStep mv@Moves {mvSender} moveId move step =
  stepCall mv move step >>= \case
    Left e -> pure $ Left $ SEChain e
    Right (target, calldata) ->
      submitTransaction mvSender (TxMove step moveId) target calldata >>= \case
        Right _ -> pure $ Right ()
        Left SEInFlight -> pure $ Right ()
        Left e -> pure $ Left e

runMoves :: Moves -> IO ()
runMoves mv = forever $ movesRound mv >> threadDelay movesInterval
{-# INLINE runMoves #-}

-- | One pass over the pending moves that no request holds. A pass or a move that fails is logged, and the lane goes on.
movesRound :: Moves -> IO ()
movesRound mv =
  ( do
      moveIds <- withStore mv pendingMoveIds
      unless (null moveIds) $
        latestBlock (ctChain $ mvContracts mv) >>= \case
          Left e -> logWarn $ "names moves: the round waits for the chain: " <> tshow e
          Right tip -> forM_ moveIds $ \moveId ->
            withClaim mv moveId (withStore mv (`getNameMoveRow` moveId) >>= mapM_ (follow mv tip))
              `catchOwn'` \e -> logError ("names moves: move " <> tshow moveId <> " failed; the next pass follows it: " <> tshow e)
  )
    `catchOwn'` \e -> logError ("names moves: the round failed; the next pass will run: " <> tshow e)

-- | One step for a pending move, from its current step's transactions as the sender settled them: a mined one moves it on,
-- a reverted one or a passed deadline settles it reverted, and a step with none pending is sent.
follow :: Moves -> Block -> NameMoveRow -> IO ()
follow mv Block {blockTimestamp} NameMoveRow {nmId, nmMove = move@NameMove {deadline}, nmStep} = do
  txs <- filter ((== TxMove nmStep nmId) . ntFor) <$> withStore mv (`moveTransactions` nmId)
  case [ntHash | NameTransaction {ntHash, ntState = TxSettled TSMinedAt {}} <- txs] of
    mined : _ -> case nextStep nmStep of
      Nothing -> settle $ MOMoved mined
      Just next -> do
        now <- mvNow mv
        withStore mv $ \db -> setNameMoveStep db nmId next now
        send next
    []
      | any ((== TxPending) . ntState) txs -> pure ()
      | not (null [() | NameTransaction {ntState = TxSettled TSRevertedAt {}} <- txs]) -> settle $ MOReverted nmStep $ if expired then Just RNSignatureExpired else Nothing
      | expired -> settle $ MOReverted nmStep $ Just RNSignatureExpired
      | otherwise -> send nmStep
  where
    expired = blockTimestamp > deadline
    send step =
      sendStep mv nmId move step >>= \case
        Left (SEChain (ChainReverted name)) -> settle $ MOReverted step $ revertName name
        Left e -> logWarn $ "names moves: move " <> tshow nmId <> " waits: " <> tshow e
        Right () -> pure ()
    settle outcome = do
      now <- mvNow mv
      void $ withStore mv $ \db -> settleNameMove db nmId outcome now

nextStep :: MoveStep -> Maybe MoveStep
nextStep = \case
  MSRelease -> Just MSAccept
  MSAccept -> Just MSClaim
  MSClaim -> Nothing

-- | Runs the action only when nobody else holds the move, else does nothing.
withClaim :: Moves -> MoveId -> IO () -> IO ()
withClaim Moves {mvClaimed} moveId action = do
  claimed <- atomically $ do
    held <- readTVar mvClaimed
    if S.member moveId held then pure False else True <$ writeTVar mvClaimed (S.insert moveId held)
  if claimed then action `finally` atomically (modifyTVar' mvClaimed $ S.delete moveId) else pure ()

-- | Holds a move just stored while its release is sent, so the lane cannot send it too.
withHeld :: Moves -> MoveId -> IO a -> IO a
withHeld Moves {mvClaimed} moveId =
  bracket_ (atomically $ modifyTVar' mvClaimed $ S.insert moveId) (atomically $ modifyTVar' mvClaimed $ S.delete moveId)

withStore :: Moves -> (DB.Connection -> IO a) -> IO a
withStore Moves {mvStore} = withTransaction mvStore
{-# INLINE withStore #-}

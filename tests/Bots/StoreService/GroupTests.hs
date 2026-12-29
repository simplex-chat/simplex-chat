{-# LANGUAGE OverloadedStrings #-}

module Bots.StoreService.GroupTests where

import StoreService.Config (GroupConfig (..))
import StoreService.Group (StoreGroupEvent (..), TrackerAction (..), coalesceTrackerRefreshes, inertGroupConfig, trackerDecision)
import StoreService.Group.Command
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Simplex.Chat.Badges (BadgeType (..))
import Simplex.Chat.Badges.Code (BadgeCode, badgeCodeText, nameLength, randomBadgeCode)
import Simplex.Chat.Badges.Types (BadgeCodePaymentStatus (..))
import Simplex.Chat.Bot.ManagedGroup (ManagedGroupEvent (..), noOwnerHint, orphanHint)
import Simplex.Chat.Controller (ChatCommand (AcceptMember, DeleteGroup, MemberRole))
import Simplex.Chat.Library.Commands (parseChatCommand)
import Simplex.Chat.Types (GroupProfile (..))
import Simplex.Chat.Types.Shared (GroupMemberRole (..))
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Util (tshow)
import Test.Hspec

badgeGroupTests :: Spec
badgeGroupTests = describe "badge group" $ do
  let p = groupCmdAction GROwner
      issueUsage = ReplyText "Usage: /issue <kind> [<length>] [years <Y> | months <M>] [uses <N>] [until <YYYY-MM-DD>]\nname <length>: length 6–63, years 2–10, until <YYYY-MM-DD>\nsupporter, legend, investor: months 1–12, uses 1–1000\ne.g. /issue name 6 years 5 · /issue supporter months 12"
      bulkUsage = ReplyText "Usage: /bulk <kind> [months <M>] count <N>\nsupporter, legend, investor: months 1–12, count 1–100\ne.g. /bulk legend months 3 count 10"
      revokeUsage = ReplyText "Usage: /revoke <code>"
  it "issue defaults" $ p "/issue supporter" `shouldBe` RunCmd (GCIssue BTSupporter 1 1 CPSFree)
  it "issue with months and uses" $ p "/issue legend months 6 uses 50" `shouldBe` RunCmd (GCIssue BTLegend 6 50 CPSFree)
  it "bulk with count" $ p "/bulk supporter count 20" `shouldBe` RunCmd (GCBulk BTSupporter 1 20)
  it "issue and bulk take every badge type" $ do
    map p ["/issue supporter", "/issue legend", "/issue investor"]
      `shouldBe` map (\bt -> RunCmd (GCIssue bt 1 1 CPSFree)) [BTSupporter, BTLegend, BTInvestor]
    map p ["/bulk supporter count 2", "/bulk legend count 2", "/bulk investor count 2"]
      `shouldBe` map (\bt -> RunCmd (GCBulk bt 1 2)) [BTSupporter, BTLegend, BTInvestor]
  it "parses the examples in the usage replies" $ do
    p "/issue supporter months 12" `shouldBe` RunCmd (GCIssue BTSupporter 12 1 CPSFree)
    p "/issue investor uses 50" `shouldBe` RunCmd (GCIssue BTInvestor 1 50 CPSFree)
    p "/bulk legend months 3 count 10" `shouldBe` RunCmd (GCBulk BTLegend 3 10)
  it "rejects a length, the names unit or the other command's option for a badge" $ do
    map p ["/issue supporter 6", "/issue supporter years 2", "/issue legend months 3 years 2", "/issue supporter count 2", "/issue supporter uses 2 months 3"]
      `shouldBe` replicate 5 issueUsage
    map p ["/bulk supporter 6 count 2", "/bulk supporter years 2 count 2", "/bulk supporter count 2 uses 2", "/bulk supporter uses 2 count 2", "/bulk supporter count 2 months 3"]
      `shouldBe` replicate 5 bulkUsage
  it "rejects values past the upper bounds" $ do
    p "/issue supporter uses 1001" `shouldBe` issueUsage
    p "/bulk supporter count 101" `shouldBe` bulkUsage
    p "/issue supporter months 13" `shouldBe` issueUsage
  it "rejects zero values" $ do
    p "/bulk supporter count 0" `shouldBe` bulkUsage
    p "/issue supporter months 0" `shouldBe` issueUsage
  it "rejects values past the machine word" $ do
    let past64 = tshow (2 ^ (64 :: Int) + 1 :: Integer)
    p ("/issue supporter uses " <> past64) `shouldBe` issueUsage
    p ("/bulk supporter count " <> past64) `shouldBe` bulkUsage
    p ("/issue supporter months " <> past64) `shouldBe` issueUsage
  it "accepts the upper bounds" $ do
    p "/issue supporter uses 1000" `shouldBe` RunCmd (GCIssue BTSupporter 1 1000 CPSFree)
    p "/bulk supporter count 100" `shouldBe` RunCmd (GCBulk BTSupporter 1 100)
    p "/issue supporter months 12" `shouldBe` RunCmd (GCIssue BTSupporter 12 1 CPSFree)
  it "revoke" $ do
    code <- newCode
    p ("/revoke " <> badgeCodeText code) `shouldBe` RunCmd (GCRevoke code)
  it "authorization, per role, as (issue, bulk, revoke)" $ do
    someCode <- newCode
    let runs role t = case groupCmdAction role t of
          RunCmd _ -> True
          _ -> False
        allowed role =
          ( runs role "/issue supporter",
            runs role "/bulk supporter count 1",
            runs role ("/revoke " <> badgeCodeText someCode)
          )
        roles = [GRUnknown "future", GRRelay, GRObserver, GRAuthor, GRMember, GRModerator, GRAdmin, GROwner]
    map (\role -> (role, allowed role)) roles
      `shouldBe` [ (GRUnknown "future", (False, False, False)),
                   (GRRelay, (False, False, False)),
                   (GRObserver, (False, False, False)),
                   (GRAuthor, (False, False, False)),
                   (GRMember, (False, False, False)),
                   (GRModerator, (True, True, False)),
                   (GRAdmin, (True, True, True)),
                   (GROwner, (True, True, True))
                 ]
  describe "log hints give commands --run-cli parses for a group name with a space" $ do
    let hintCommands = map (T.takeWhile (/= ',')) . drop 1 . T.splitOn " with "
        parsedHint hint = map (\cmd -> (cmd, parseChatCommand (encodeUtf8 cmd))) (hintCommands hint)
    it "owner" $
      case parsedHint (T.replace "<member>" "alice" $ noOwnerHint "SimpleX Badges_1") of
        [(_, Right (MemberRole g m GROwner)), (_, Right (AcceptMember g' m' GROwner))] -> [(g, m), (g', m')] `shouldBe` replicate 2 ("SimpleX Badges_1", "alice")
        cmds -> expectationFailure $ "owner commands parsed as " <> show cmds
    it "orphan group" $
      case parsedHint (orphanHint "SimpleX Badges_1") of
        [(_, Right (DeleteGroup g))] -> g `shouldBe` "SimpleX Badges_1"
        cmds -> expectationFailure $ "delete command parsed as " <> show cmds
  describe "classifying a group message" $ do
    it "answers an advertised command that does not parse" $ do
      map p
        [ "/issue",
          "/issue supporter uses 0",
          "/issue supporter 3",
          "/issue suporter",
          "/issue supporter  uses 5",
          "/bulk supporter",
          "/revoke",
          "/revoke not-a-badge-code"
        ]
        `shouldBe` replicate 5 issueUsage <> [bulkUsage, revokeUsage, revokeUsage]
    it "answers a mistyped command with its usage to a sender who may run it, and tells others who may" $ do
      map (`groupCmdAction` "/issue supporter uses 0") [GRMember, GRModerator, GRAdmin]
        `shouldBe` [ReplyText "Only moderators can generate codes.", issueUsage, issueUsage]
      map (`groupCmdAction` "/bulk supporter") [GRMember, GRModerator, GRAdmin]
        `shouldBe` [ReplyText "Only moderators can generate codes.", bulkUsage, bulkUsage]
      map (`groupCmdAction` "/revoke not-a-badge-code") [GRMember, GRModerator, GRAdmin]
        `shouldBe` replicate 2 (ReplyText "Only admins can revoke codes.") <> [revokeUsage]
    it "runs a name code command for a moderator and above, telling a member it is for moderators" $ do
      Just six <- pure $ nameLength 6
      map (`groupCmdAction` "/issue name 6") [GRMember, GRModerator, GRAdmin, GROwner]
        `shouldBe` [ReplyText "Only moderators can generate codes.", RunCmd (GCIssueName six 2 CPSFree Nothing), RunCmd (GCIssueName six 2 CPSFree Nothing), RunCmd (GCIssueName six 2 CPSFree Nothing)]
    it "runs /unavailable and /available with the rest of the message as the name for an admin and an owner, telling others it is for admins, and answers either without a name with its usage" $ do
      let roles = [GRMember, GRModerator, GRAdmin, GROwner]
          adminUp refusal cmd = replicate 2 (ReplyText refusal) <> replicate 2 (RunCmd (GCNameList cmd))
      map (`groupCmdAction` "/unavailable Boko Haram") roles `shouldBe` adminUp "Only admins can make a name unavailable." (NLUnavailable "Boko Haram")
      map (`groupCmdAction` "/available hamas") roles `shouldBe` adminUp "Only admins can make a name available again." (NLAvailable "hamas")
      map p ["/unavailable", "/available"] `shouldBe` [ReplyText "Usage: /unavailable <name>", ReplyText "Usage: /available <name>"]
    it "runs /balance, /record_refund and /close only for an owner, telling others it is for owners" $ do
      let roles = [GRMember, GRModerator, GRAdmin, GROwner]
          ownerOnly refusal cmd = replicate 3 (ReplyText refusal) <> [RunCmd (GCMoney cmd)]
      map (`groupCmdAction` "/balance s") roles `shouldBe` ownerOnly "Only owners can show an order's balance." (MCBalance "s")
      map (`groupCmdAction` "/record_refund inv-s 10000") roles `shouldBe` ownerOnly "Only owners can record a balance refund." (MCRecordRefund "inv-s" 10000)
      map (`groupCmdAction` "/close inv-f") roles `shouldBe` ownerOnly "Only owners can close a failed order." (MCClose "inv-f")
      groupCmdAction GRAdmin "/record_refund s" `shouldBe` ReplyText "Only owners can record a balance refund."
      p "/refund s 10000" `shouldBe` IgnoreMsg
    it "runs /sale, /sale on and /sale off only for an owner, telling others it is for owners, and answers another word with its usage to an owner" $ do
      let roles = [GRMember, GRModerator, GRAdmin, GROwner]
          ownerOnly cmd = replicate 3 (ReplyText "Only owners can show or switch registration.") <> [RunCmd (GCSale cmd)]
      map (`groupCmdAction` "/sale") roles `shouldBe` ownerOnly SCStatus
      map (`groupCmdAction` "/sale on") roles `shouldBe` ownerOnly (SCSale True)
      map (`groupCmdAction` "/sale off") roles `shouldBe` ownerOnly (SCSale False)
      map (`groupCmdAction` "/sale x") roles `shouldBe` replicate 3 (ReplyText "Only owners can show or switch registration.") <> [ReplyText "Usage: /sale [on|off]"]
    it "answers a malformed /balance, /record_refund or /close with its usage" $
      map p ["/balance", "/balance s junk", "/record_refund s", "/record_refund s 0", "/record_refund s -5", "/record_refund s 100.00", "/record_refund s 99999999999999999999", "/close", "/close s junk"]
        `shouldBe` replicate 2 (ReplyText "Usage: /balance <reference>")
          <> replicate 5 (ReplyText "Usage: /record_refund <reference> <cents>")
          <> replicate 2 (ReplyText "Usage: /close <reference>")
    it "accepts a command padded with whitespace" $ do
      p " /issue supporter " `shouldBe` RunCmd (GCIssue BTSupporter 1 1 CPSFree)
      p "\t/bulk supporter count 1" `shouldBe` RunCmd (GCBulk BTSupporter 1 1)
    it "says nothing to anything that is not an advertised command" $
      map p ["", "hello", "issue supporter", "/issued supporter", "/help", "see /issue above"]
        `shouldBe` replicate 6 IgnoreMsg
    it "tells a sender a command they may not run is for moderators" $ do
      map (`groupCmdAction` "/issue supporter") [GRMember, GRAuthor] `shouldBe` replicate 2 (ReplyText "Only moderators can generate codes.")
      groupCmdAction GRMember "/bulk supporter count 1" `shouldBe` ReplyText "Only moderators can generate codes."
    it "tells a sender below admin that their revoke did not happen" $ do
      code <- newCode
      map (`groupCmdAction` ("/revoke " <> badgeCodeText code)) [GRMember, GRModerator]
        `shouldBe` replicate 2 (ReplyText "Only admins can revoke codes. This code is now visible to all members.")
  describe "configured group name and description" $ do
    let cfg name descr = GroupConfig {gDisplayName = name, gDescription = descr, gNameCodesPerDay = 10}
        profile name descr =
          GroupProfile
            { displayName = name,
              fullName = "",
              shortDescr = Nothing,
              description = descr,
              image = Nothing,
              publicGroup = Nothing,
              groupPreferences = Nothing,
              memberAdmission = Nothing,
              chatLayout = Nothing
            }
    it "says nothing when the config matches the group profile" $ do
      inertGroupConfig (cfg "SimpleX Badges" (Just "badge ops desk")) (profile "SimpleX Badges" (Just "badge ops desk"))
        `shouldBe` Nothing
      inertGroupConfig (cfg "SimpleX Badges" Nothing) (profile "SimpleX Badges" Nothing) `shouldBe` Nothing
    it "says nothing when an omitted description meets an empty one" $
      inertGroupConfig (cfg "SimpleX Badges" Nothing) (profile "SimpleX Badges" (Just "")) `shouldBe` Nothing
    it "reports a name the config would change" $
      inertGroupConfig (cfg "SimpleX Badges 2026" (Just "badge ops desk")) (profile "SimpleX Badges" (Just "badge ops desk"))
        `shouldBe` Just "badge group config is not applied to an existing group: display_name \"SimpleX Badges 2026\", group has \"SimpleX Badges\""
    it "shows a non-ASCII name as written" $
      inertGroupConfig (cfg "Значки" Nothing) (profile "SimpleX Badges" Nothing)
        `shouldBe` Just "badge group config is not applied to an existing group: display_name \"Значки\", group has \"SimpleX Badges\""
    it "reports a description the config would change or remove" $ do
      inertGroupConfig (cfg "SimpleX Badges" (Just "new desk")) (profile "SimpleX Badges" (Just "badge ops desk"))
        `shouldBe` Just "badge group config is not applied to an existing group: description \"new desk\", group has \"badge ops desk\""
      inertGroupConfig (cfg "SimpleX Badges" Nothing) (profile "SimpleX Badges" (Just "badge ops desk"))
        `shouldBe` Just "badge group config is not applied to an existing group: description \"\", group has \"badge ops desk\""
    it "reports both fields when both would change" $
      inertGroupConfig (cfg "SimpleX Badges 2026" (Just "new desk")) (profile "SimpleX Badges" Nothing)
        `shouldBe` Just
          "badge group config is not applied to an existing group: \
          \display_name \"SimpleX Badges 2026\", group has \"SimpleX Badges\"; \
          \description \"new desk\", group has \"\""
  describe "tracker" $
    it "edits within 24h, reposts after" $ do
      let t0 = UTCTime (fromGregorian 2026 1 1) 0
          within = addUTCTime (23 * 3600) t0
          past = addUTCTime (25 * 3600) t0
      trackerDecision within t0 `shouldBe` Edit
      trackerDecision past t0 `shouldBe` Repost
  describe "coalescing tracker refreshes" $ do
    it "keeps the last refresh of each code" $ do
      code1 <- newCode
      code2 <- newCode
      coalesceTrackerRefreshes [MGEOther (GETracker 1 code1), MGEOther (GETracker 2 code2), MGEOther (GETracker 1 code1)]
        `shouldBe` [MGEOther (GETracker 2 code2), MGEOther (GETracker 1 code1)]
    it "keeps every other event, in order" $ do
      code <- newCode
      coalesceTrackerRefreshes
        [ MGECommand 7 GRAdmin "a",
          MGEOther (GETracker 1 code),
          MGEJoined 7,
          MGEOther (GETracker 1 code)
        ]
        `shouldBe` [MGECommand 7 GRAdmin "a", MGEJoined 7, MGEOther (GETracker 1 code)]

newCode :: IO BadgeCode
newCode = C.newRandom >>= randomBadgeCode

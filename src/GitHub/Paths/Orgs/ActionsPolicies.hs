{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE OverloadedStrings #-}
module GitHub.Paths.Orgs.ActionsPolicies where

import           Data.Aeson            (Value, encode)
import           Data.Text             (Text)
import qualified Data.Text             as Text
import           GitHub.Data.Request   (CommandMethod (Post, Put), RW (..),
                                        Request, command, query)
import           GitHub.Types.Settings (ActionsPolicies)

addPolicyR :: Text -> Value -> Request 'RW Value
addPolicyR org =
    command Post ["orgs", org, "actions", "policies"] . encode

-- | The most a page holds: an org has a few policies, not a hundred.
getPoliciesR :: Text -> Request 'RO ActionsPolicies
getPoliciesR org =
    query ["orgs", org, "actions", "policies"] [("per_page", Just "100")]

getPolicyR :: Text -> Int -> Request 'RO Value
getPolicyR org pId =
    query ["orgs", org, "actions", "policies", Text.pack $ show pId] []

updatePolicyR :: Text -> Int -> Value -> Request 'RW Value
updatePolicyR org pId =
    command Put ["orgs", org, "actions", "policies", Text.pack $ show pId] . encode

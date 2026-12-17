module Types.SecurityGroupActions exposing (ComparableSecurityGroupActionId, CreationOverQuota(..), CreationSource(..), SecurityGroupAction, SecurityGroupActionId(..), fromComparableSecurityGroupActionId, initPendingRulesChanges, initPendingSecurityGroupChanges, initSecurityGroupAction, toComparableSecurityGroupActionId)

import OpenStack.Types exposing (SecurityGroupUuid, ServerUuid)


type CreationSource
    = AutomaticDefaultGroup
    | UserCreatedGroup


type SecurityGroupActionId
    = ExtantGroup SecurityGroupUuid
    | NewGroup String


type alias ComparableSecurityGroupActionId =
    String


toComparableSecurityGroupActionId : SecurityGroupActionId -> ComparableSecurityGroupActionId
toComparableSecurityGroupActionId actionId =
    case actionId of
        ExtantGroup uuid ->
            "extant::" ++ uuid

        NewGroup name ->
            "new::" ++ name


fromComparableSecurityGroupActionId : ComparableSecurityGroupActionId -> SecurityGroupActionId
fromComparableSecurityGroupActionId comparableId =
    comparableId
        |> String.split "::"
        |> (\segments ->
                case segments of
                    "extant" :: uuid :: [] ->
                        ExtantGroup uuid

                    "new" :: name :: [] ->
                        NewGroup name

                    _ ->
                        ExtantGroup "unknown"
           )


{-| Whether Neutron refused to create a new group because the project's security group quota is full.

  - `OverQuotaUnconfirmed`: refused, but the listing of groups at hand predates the refusal, so another client may have just created the group with the last of the quota.
  - `OverQuotaConfirmed`: a listing of groups received since the refusal doesn't have the group.

-}
type CreationOverQuota
    = NotOverQuota
    | OverQuotaUnconfirmed
    | OverQuotaConfirmed


type alias SecurityGroupAction =
    { pendingCreation : Bool
    , creationOverQuota : CreationOverQuota
    , pendingDeletion : Bool
    , pendingServerChanges :
        { updates : Int
        , errors : List String
        }
    , pendingServerLinkage : Maybe ServerUuid
    , pendingSecurityGroupChanges :
        { updates : Int
        , errors : List String
        }
    , pendingRuleChanges :
        { creations : Int
        , deletions : Int
        , errors : List String
        }
    }


initSecurityGroupAction : SecurityGroupAction
initSecurityGroupAction =
    { pendingCreation = False
    , creationOverQuota = NotOverQuota
    , pendingDeletion = False
    , pendingServerChanges = { updates = 0, errors = [] }
    , pendingServerLinkage = Nothing
    , pendingSecurityGroupChanges = initPendingSecurityGroupChanges
    , pendingRuleChanges = initPendingRulesChanges
    }


initPendingSecurityGroupChanges : { updates : Int, errors : List String }
initPendingSecurityGroupChanges =
    { updates = 0
    , errors = []
    }


initPendingRulesChanges : { creations : Int, deletions : Int, errors : List String }
initPendingRulesChanges =
    { creations = 0
    , deletions = 0
    , errors = []
    }

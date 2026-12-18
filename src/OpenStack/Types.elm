module OpenStack.Types exposing
    ( AccessRule
    , AccessRuleAccessKey
    , AccessRuleAccessLevel(..)
    , AccessRuleAccessTo
    , AccessRuleAccessType(..)
    , AccessRuleState(..)
    , AccessRuleUuid
    , ApplicationCredential
    , ApplicationCredentialSecret
    , ApplicationCredentialUuid
    , AttachmentUuid
    , AuthTokenString
    , ComputeQuota
    , ConsoleUrl
    , CreateAccessRuleRequest
    , CreateServerRequest
    , CreateShareRequest
    , CreateVolumeRequest
    , CredentialsForAuthToken(..)
    , Ec2Credential
    , Endpoint
    , EndpointInterface(..)
    , ExportLocation
    , ExportLocationUuid
    , Flavor
    , FlavorId
    , FloatingIp
    , Image
    , ImageStatus(..)
    , ImageUuid
    , ImageVisibility(..)
    , IpAddressStatus(..)
    , IpAddressUuid
    , IpAddressValue
    , Keypair
    , KeypairFingerprint
    , KeypairIdentifier
    , KeypairName
    , KeystoneUrl
    , LimitResourceName(..)
    , MetadataItem
    , MetadataKey
    , MetadataValue
    , NameAndUuid
    , Network
    , NetworkQuota
    , NetworkUuid
    , OpenstackLogin
    , Port
    , PortUuid
    , ProjectDescription
    , ProjectLimit
    , ProjectUsage
    , ProjectUuid
    , PublicKey
    , QuotaCapacity
    , QuotaItem
    , QuotaItemLimit(..)
    , Region
    , RegionDescription
    , RegionId
    , RegisteredLimit
    , ScopedAuthToken
    , SecurityGroup
    , SecurityGroupTag
    , SecurityGroupTagUpdate(..)
    , SecurityGroupTemplate
    , SecurityGroupUpdate
    , SecurityGroupUuid
    , Server
    , ServerDetails
    , ServerEvent
    , ServerFault
    , ServerLockStatus(..)
    , ServerPassword
    , ServerPowerState(..)
    , ServerSecurityGroup
    , ServerSecurityGroupUpdate(..)
    , ServerStatus(..)
    , ServerTag
    , ServerUuid
    , Service
    , ServiceCatalog
    , Share
    , ShareDescription
    , ShareName
    , ShareProtocol(..)
    , ShareQuota
    , ShareSize
    , ShareStatus(..)
    , ShareType
    , ShareTypeName
    , ShareUuid
    , ShareVisibility
    , SynchronousAPIError
    , UnscopedAuthToken
    , UsageResourceName(..)
    , UserUuid
    , Volume
    , VolumeAttachment
    , VolumeAttachmentDevice
    , VolumeDescription
    , VolumeName
    , VolumeQuota
    , VolumeSize
    , VolumeStatus(..)
    , VolumeTag
    , VolumeUuid
    , accessRuleAccessLevelToApiString
    , accessRuleAccessLevelToHumanString
    , accessRuleAccessTypeToString
    , accessRuleStateToString
    , boolToShareVisibility
    , defaultShareTypeNameForProtocol
    , imageVisibilityToString
    , isVolumeTransitioning
    , securityGroupExoTags
    , securityGroupTaggedAs
    , serverPowerStateToString
    , serverStatusToString
    , shareProtocolToString
    , shareStatusToString
    , shareVisibilityToString
    , stringToAccessRuleAccessLevel
    , stringToAccessRuleAccessType
    , stringToAccessRuleState
    , stringToServerStatus
    , stringToShareProtocol
    , stringToShareStatus
    , volumeExoTags
    , volumeStatusToString
    )

import Dict
import Helpers.RemoteDataPlusPlus as RDPP
import Json.Encode
import OpenStack.HelperTypes as HelperTypes
import OpenStack.SecurityGroupRule as SecurityGroupRule exposing (SecurityGroupRule, SecurityGroupRuleTemplate)
import Time
import Types.Error exposing (HttpErrorWithBody)



{-
   Types that match structure of data returned from OpenStack API, used for
   decoding JSON and representing state of OpenStack resources.
-}


type alias MetadataItem =
    { key : MetadataKey
    , value : MetadataValue
    }


type alias MetadataKey =
    String


type alias MetadataValue =
    String


type alias QuotaItem =
    -- OpenStack uses -1 for "no limit", and we'll use the `Unlimited` variant of the `QuotaItemLimit` type in that case
    { inUse : Int
    , limit : QuotaItemLimit
    }


type QuotaItemLimit
    = Limit Int
    | Unlimited


{-| The number of operations available for a quota e.g. launches, given some usage & limit.

`capacity` counts whole operations, such as launching a server, so it is the
limit's remaining headroom divided by what one operation consumes.

`required` is what usage would become were one such operation carried out.

`inUse` and `limit` are in the resource's own units, so that a constraint can be
explained to a user.

A capacity of zero says the operation does not fit, which is the same thing as
its exceeding the quota: there is no room for even one.

A quota with no limit yields no capacity value at all, since an absent limit
constrains nothing.

-}
type alias QuotaCapacity resource =
    { resource : resource
    , capacity : Int
    , required : Int
    , inUse : Int
    , limit : Int
    }


type LimitResourceName
    = LimitResourceName String


type alias RegisteredLimit =
    { id : String
    , regionId : Maybe RegionId
    , resourceName : LimitResourceName
    , defaultLimit : Int
    , description : Maybe String
    }


type alias ProjectLimit =
    { id : String
    , projectId : ProjectUuid
    , regionId : Maybe RegionId
    , resourceName : LimitResourceName
    , resourceLimit : Int
    , description : Maybe String
    }


type UsageResourceName
    = UsageResourceName String


type alias ProjectUsage =
    { resourceName : UsageResourceName
    , resourceUsage : Int
    }


type alias SynchronousAPIError =
    { message : String
    , code : Int
    }



-- Keystone


type alias KeystoneUrl =
    HelperTypes.Url


type alias ScopedAuthToken =
    -- Todo re-order these so it is consistent with the order in UnscopedAuthToken?
    { catalog : ServiceCatalog
    , project : NameAndUuid
    , projectDomain : NameAndUuid
    , user : NameAndUuid
    , userDomain : NameAndUuid
    , expiresAt : Time.Posix
    , tokenValue : AuthTokenString
    }


type alias UnscopedAuthToken =
    { expiresAt : Time.Posix
    , tokenValue : AuthTokenString
    }


type alias AuthTokenString =
    String


type alias ApplicationCredential =
    { uuid : ApplicationCredentialUuid
    , secret : ApplicationCredentialSecret
    }


{-| An EC2/S3-style credential pair from Keystone's OS-EC2 extension. `access`/`secret` are the S3
access key id + secret; `tenantId` is the project the credential is scoped to (the OS-EC2 list spans
all of a user's projects, so callers filter on this). NOTE: `secret` is sensitive, never log it or
interpolate it into an ErrorContext.
-}
type alias Ec2Credential =
    { access : String
    , secret : String
    , tenantId : ProjectUuid
    }


type alias ApplicationCredentialUuid =
    String


type alias ApplicationCredentialSecret =
    String


type alias NameAndUuid =
    { name : String
    , uuid : HelperTypes.Uuid
    }


type alias UserUuid =
    HelperTypes.Uuid


type alias ProjectUuid =
    HelperTypes.Uuid


type alias ServiceCatalog =
    List Service


type alias ProjectDescription =
    String


type alias Service =
    { name : String
    , type_ : String
    , endpoints : List Endpoint
    }


type alias Endpoint =
    { interface : EndpointInterface
    , url : HelperTypes.Url
    , regionId : RegionId
    }


type EndpointInterface
    = Public
    | Admin
    | Internal


type alias OpenstackLogin =
    { authUrl : KeystoneUrl
    , userDomain : String
    , username : String
    , password : String
    }


type CredentialsForAuthToken
    = TokenCreds KeystoneUrl UnscopedAuthToken ProjectUuid
    | AppCreds KeystoneUrl String ApplicationCredential


type alias Region =
    { id : RegionId
    , description : RegionDescription
    }


type alias RegionId =
    String


type alias RegionDescription =
    String



-- Glance


type alias Image =
    { name : String
    , status : ImageStatus
    , uuid : ImageUuid
    , size : Maybe Int
    , checksum : Maybe String
    , diskFormat : Maybe String
    , containerFormat : Maybe String
    , tags : List String
    , projectUuid : HelperTypes.Uuid
    , visibility : ImageVisibility
    , additionalProperties : Dict.Dict String String
    , createdAt : Time.Posix
    , osDistro : Maybe String
    , osVersion : Maybe String
    , protected : Bool
    , imageType : Maybe String
    , minDiskGB : Maybe Int
    }


type alias ImageUuid =
    HelperTypes.Uuid


type ImageStatus
    = ImageQueued
    | ImageSaving
    | ImageActive
    | ImageKilled
    | ImageDeleted
    | ImagePendingDelete
    | ImageDeactivated


type ImageVisibility
    = ImagePublic
    | ImageCommunity
    | ImageShared
    | ImagePrivate


imageVisibilityToString : ImageVisibility -> String
imageVisibilityToString imageVisibility =
    case imageVisibility of
        ImagePublic ->
            "Public"

        ImageCommunity ->
            "Community"

        ImageShared ->
            "Shared"

        ImagePrivate ->
            "Private"



-- Nova


type alias Keypair =
    { name : KeypairName
    , publicKey : PublicKey
    , fingerprint : KeypairFingerprint
    }


type alias KeypairName =
    String


type alias KeypairIdentifier =
    ( KeypairName, KeypairFingerprint )


type alias PublicKey =
    String


type alias KeypairFingerprint =
    String


type alias Flavor =
    { id : FlavorId
    , name : String
    , description : Maybe String
    , vcpu : Int
    , ram_mb : Int
    , disk_root : Int
    , disk_ephemeral : Int
    , extra_specs : List MetadataItem
    }


type alias FlavorId =
    String


type alias Server =
    { name : String
    , uuid : ServerUuid
    , details : ServerDetails
    , consoleUrl : RDPP.RemoteDataPlusPlus HttpErrorWithBody ConsoleUrl
    }


type alias ServerUuid =
    HelperTypes.Uuid


type alias ConsoleUrl =
    HelperTypes.Url


type ServerStatus
    = ServerActive
    | ServerBuild
    | ServerDeleted
    | ServerError
    | ServerHardReboot
    | ServerMigrating
    | ServerPassword
    | ServerPaused
    | ServerReboot
    | ServerRebuild
    | ServerRescue
    | ServerResize
    | ServerRevertResize
    | ServerShelved
    | ServerShelvedOffloaded
    | ServerShutoff
    | ServerSoftDeleted
    | ServerStopped
    | ServerSuspended
    | ServerUnknown
    | ServerVerifyResize


serverStatusToString : ServerStatus -> String
serverStatusToString serverStatus =
    case serverStatus of
        ServerActive ->
            "Active"

        ServerBuild ->
            "Build"

        ServerDeleted ->
            "Deleted"

        ServerError ->
            "Error"

        ServerHardReboot ->
            "HardReboot"

        ServerMigrating ->
            "Migrating"

        ServerPassword ->
            "Password"

        ServerPaused ->
            "Paused"

        ServerReboot ->
            "Reboot"

        ServerRebuild ->
            "Rebuild"

        ServerRescue ->
            "Rescue"

        ServerResize ->
            "Resize"

        ServerRevertResize ->
            "RevertResize"

        ServerShelved ->
            "Shelved"

        ServerShelvedOffloaded ->
            "ShelvedOffloaded"

        ServerShutoff ->
            "Shutoff"

        ServerSoftDeleted ->
            "SoftDeleted"

        ServerStopped ->
            "Stopped"

        ServerSuspended ->
            "Suspended"

        ServerUnknown ->
            "Unknown"

        ServerVerifyResize ->
            "VerifyResize"


stringToServerStatus : String -> Result String ServerStatus
stringToServerStatus status =
    case status of
        "Active" ->
            Result.Ok ServerActive

        "Build" ->
            Result.Ok ServerBuild

        "Deleted" ->
            Result.Ok ServerDeleted

        "Error" ->
            Result.Ok ServerError

        "HardReboot" ->
            Result.Ok ServerHardReboot

        "Migrating" ->
            Result.Ok ServerMigrating

        "Password" ->
            Result.Ok ServerPassword

        "Paused" ->
            Result.Ok ServerPaused

        "Reboot" ->
            Result.Ok ServerReboot

        "Rebuild" ->
            Result.Ok ServerRebuild

        "Rescue" ->
            Result.Ok ServerRescue

        "Resize" ->
            Result.Ok ServerResize

        "RevertResize" ->
            Result.Ok ServerRevertResize

        "Shelved" ->
            Result.Ok ServerShelved

        "ShelvedOffloaded" ->
            Result.Ok ServerShelvedOffloaded

        "Shutoff" ->
            Result.Ok ServerShutoff

        "SoftDeleted" ->
            Result.Ok ServerSoftDeleted

        "Stopped" ->
            Result.Ok ServerStopped

        "Suspended" ->
            Result.Ok ServerSuspended

        "Unknown" ->
            Result.Ok ServerUnknown

        "VerifyResize" ->
            Result.Ok ServerVerifyResize

        _ ->
            Result.Err ("Unrecognized server status: " ++ status)


type ServerPowerState
    = PowerNoState
    | PowerRunning
    | PowerPaused
    | PowerShutdown
    | PowerCrashed
    | PowerSuspended


serverPowerStateToString : ServerPowerState -> String
serverPowerStateToString serverPowerState =
    case serverPowerState of
        PowerNoState ->
            "PowerNoState"

        PowerRunning ->
            "PowerRunning"

        PowerPaused ->
            "PowerPaused"

        PowerShutdown ->
            "PowerShutdown"

        PowerCrashed ->
            "PowerCrashed"

        PowerSuspended ->
            "PowerSuspended"


type ServerLockStatus
    = ServerLocked
    | ServerUnlocked


type alias ServerDetails =
    { openstackStatus : ServerStatus
    , created : Time.Posix
    , powerState : ServerPowerState
    , imageUuid : ImageUuid
    , flavorId : FlavorId
    , keypairName : Maybe String
    , metadata : List MetadataItem
    , userUuid : UserUuid
    , volumesAttached : List VolumeUuid
    , tags : List ServerTag
    , lockStatus : ServerLockStatus
    , fault : Maybe ServerFault
    , taskState : Maybe String -- Nova OS-EXT-STS:task_state; Nothing when no task is in progress
    , taskStateReported : Bool -- False when the response leaves out OS-EXT-STS:task_state, so taskState says nothing
    }


type alias ServerFault =
    { code : Int
    , created : Time.Posix
    , message : String
    }


type alias ComputeQuota =
    { cores : QuotaItem
    , instances : QuotaItem
    , ram : QuotaItem

    -- OpenStack doesn't tell us a quantity of keypairs in use, only the limit
    , keypairsLimit : Int
    }


type alias ServerTag =
    String


type alias ServerPassword =
    String


type alias CreateServerRequest =
    { name : String
    , count : Int
    , imageUuid : ImageUuid
    , flavorId : FlavorId
    , volBackedSizeGb : Maybe VolumeSize
    , networkUuid : NetworkUuid
    , keypairName : Maybe String
    , securityGroupUuid : Maybe SecurityGroupUuid
    , userData : String
    , metadata : List ( String, Json.Encode.Value )
    }


type alias ServerEvent =
    { action : String -- This sucks, should use an enumerated type for Server Action
    , errorMessage : Maybe String
    , requestId : String
    , startTime : Time.Posix
    , userId : Maybe String
    }



-- Cinder


type alias Volume =
    { name : Maybe VolumeName
    , uuid : VolumeUuid
    , status : VolumeStatus
    , size : VolumeSize
    , description : Maybe VolumeDescription

    -- Expect Cinder to return an empty list of attachments for shelved servers.
    , attachments : List VolumeAttachment
    , imageMetadata : Maybe NameAndUuid
    , createdAt : Time.Posix
    , userUuid : UserUuid
    }


type alias CreateVolumeRequest =
    { name : VolumeName
    , size : VolumeSize
    }


{-|

    Tags for volumes providing Exosphere features.

-}
volumeExoTags : { serverMetadata : VolumeTag, deviceMetadata : VolumeTag }
volumeExoTags =
    { serverMetadata = "exoVolumes::"
    , deviceMetadata = "exoVolume::"
    }


type VolumeStatus
    = Creating
    | Available
    | Reserved
    | Attaching
    | Detaching
    | InUse
    | Maintenance
    | Deleting
    | AwaitingTransfer
    | Error
    | ErrorDeleting
    | BackingUp
    | RestoringBackup
    | ErrorBackingUp
    | ErrorRestoring
    | ErrorExtending
    | Downloading
    | Uploading
    | Retyping
    | Extending


isVolumeTransitioning : Volume -> Bool
isVolumeTransitioning { status } =
    not <|
        List.member
            status
            [ Available
            , Maintenance
            , InUse
            , AwaitingTransfer
            , Error
            , ErrorDeleting
            , ErrorBackingUp
            , ErrorRestoring
            , ErrorExtending
            ]


volumeStatusToString : VolumeStatus -> String
volumeStatusToString volumeStatus =
    case volumeStatus of
        Creating ->
            "Creating"

        Available ->
            "Available"

        Reserved ->
            "Reserved"

        Attaching ->
            "Attaching"

        Detaching ->
            "Detaching"

        InUse ->
            "InUse"

        Maintenance ->
            "Maintenance"

        Deleting ->
            "Deleting"

        AwaitingTransfer ->
            "AwaitingTransfer"

        Error ->
            "Error"

        ErrorDeleting ->
            "ErrorDeleting"

        BackingUp ->
            "BackingUp"

        RestoringBackup ->
            "RestoringBackup"

        ErrorBackingUp ->
            "ErrorBackingUp"

        ErrorRestoring ->
            "ErrorRestoring"

        ErrorExtending ->
            "ErrorExtending"

        Downloading ->
            "Downloading"

        Uploading ->
            "Uploading"

        Retyping ->
            "Retyping"

        Extending ->
            "Extending"


type alias VolumeAttachment =
    { volumeUuid : VolumeUuid
    , serverUuid : ServerUuid
    , attachmentUuid : AttachmentUuid
    , device : VolumeAttachmentDevice
    }


type alias VolumeUuid =
    HelperTypes.Uuid


type alias VolumeDescription =
    String


type alias VolumeName =
    String


type alias VolumeSize =
    Int


type alias VolumeTag =
    String


type alias AttachmentUuid =
    HelperTypes.Uuid


type alias VolumeAttachmentDevice =
    Maybe String


type alias VolumeQuota =
    { volumes : QuotaItem
    , gigabytes : QuotaItem
    }



-- Neutron


type alias FloatingIp =
    { uuid : IpAddressUuid
    , address : IpAddressValue
    , status : IpAddressStatus
    , portUuid : Maybe PortUuid
    , dnsName : Maybe String
    , dnsDomain : Maybe String
    }


type alias IpAddressValue =
    String


type alias IpAddressUuid =
    HelperTypes.Uuid


type IpAddressStatus
    = IpAddressActive
    | IpAddressDown
    | IpAddressError


type alias Network =
    { uuid : NetworkUuid
    , name : String
    , adminStateUp : Bool
    , status : String
    , isExternal : Bool
    , isShared : Bool
    }


type alias NetworkUuid =
    HelperTypes.Uuid


type alias Port =
    { uuid : PortUuid
    , deviceUuid : ServerUuid
    , adminStateUp : Bool
    , status : String
    , fixedIps : List IpAddressValue
    , networkUuid : NetworkUuid
    , deviceOwner : String
    }


type alias PortUuid =
    HelperTypes.Uuid


type alias SecurityGroup =
    { uuid : SecurityGroupUuid
    , name : String
    , description : Maybe String
    , rules : List SecurityGroupRule
    , createdAt : Time.Posix
    , tags : List SecurityGroupTag
    }


type alias SecurityGroupTemplate =
    { name : String
    , description : Maybe String
    , regionId : Maybe RegionId
    , rules : List SecurityGroupRuleTemplate
    }


type alias SecurityGroupUpdate =
    { name : String
    , description : Maybe String
    , rules : List SecurityGroupRuleTemplate
    }


type SecurityGroupTagUpdate
    = AddSecurityGroupTags (List SecurityGroupTag)
    | RemoveSecurityGroupTag SecurityGroupTag


{-|

    Tags for security groups that provide special Exosphere functionality.

-}
securityGroupExoTags : { preset : SecurityGroupTag, creatorUsernamePrefix : SecurityGroupTag }
securityGroupExoTags =
    { preset = "exo:preset"
    , creatorUsernamePrefix = "exo:creatorUsername::"
    }


securityGroupTaggedAs : SecurityGroupTag -> SecurityGroup -> Bool
securityGroupTaggedAs tag sg =
    sg.tags
        |> List.member tag


{-|

    Getting instance security groups returns a list of security groups with tags & created at omitted, & different fields for rules.

    ref. https://docs.openstack.org/api-ref/compute/#list-security-groups-by-server

-}
type alias ServerSecurityGroup =
    { uuid : SecurityGroupUuid
    , name : String
    }


type ServerSecurityGroupUpdate
    = AddServerSecurityGroup ServerSecurityGroup
    | RemoveServerSecurityGroup ServerSecurityGroup


type alias SecurityGroupUuid =
    SecurityGroupRule.SecurityGroupUuid


type alias SecurityGroupTag =
    String


type alias NetworkQuota =
    { floatingIps : QuotaItem
    }



-- Manila


type alias ShareType =
    { name : ShareTypeName
    , uuid : HelperTypes.Uuid
    }


type alias Share =
    { name : Maybe ShareName
    , uuid : ShareUuid
    , status : ShareStatus
    , size : ShareSize
    , description : Maybe ShareDescription
    , metadata : Dict.Dict String String
    , createdAt : Time.Posix
    , userUuid : UserUuid
    , visibility : ShareVisibility
    , shareProtocol : ShareProtocol
    , shareTypeName : ShareTypeName
    }


type alias AccessRule =
    { uuid : AccessRuleUuid
    , accessLevel : AccessRuleAccessLevel
    , accessType : AccessRuleAccessType
    , accessTo : AccessRuleAccessTo
    , accessKey : Maybe AccessRuleAccessKey
    , state : AccessRuleState
    , createdAt : Time.Posix
    }


type alias ShareQuota =
    { gigabytes : QuotaItem
    , snapshots : QuotaItem
    , shares : QuotaItem
    , snapshotGigabytes : QuotaItem
    , shareNetworks : Maybe QuotaItem
    , shareReplicas : Maybe QuotaItem
    , shareReplicaGigabytes : Maybe QuotaItem
    , shareGroups : Maybe QuotaItem
    , shareGroupSnapshots : Maybe QuotaItem
    , perShareGigabytes : Maybe QuotaItem
    }


type alias ExportLocation =
    { uuid : ExportLocationUuid
    , path : String
    , preferred : Bool
    }


type ShareStatus
    = ShareCreating
    | ShareCreatingFromSnapshot
    | ShareDeleting
    | ShareDeleted
    | ShareError
    | ShareErrorDeleting
    | ShareAvailable
    | ShareInactive
    | ShareManageStarting
    | ShareManageError
    | ShareUnmanageStarting
    | ShareUnmanageError
    | ShareUnmanaged
    | ShareExtending
    | ShareExtendingError
    | ShareShrinking
    | ShareShrinkingError
    | ShareShrinkingPossibleDataLossError
    | ShareMigrating
    | ShareMigratingTo
    | ShareReplicationChange
    | ShareReverting
    | ShareRevertingError
    | ShareAwaitingTransfer


type alias ShareName =
    String


type alias ShareUuid =
    String


type alias ShareSize =
    Int


type alias ShareDescription =
    String


type ShareProtocol
    = CephFS
    | UnsupportedShareProtocol String


type alias ShareTypeName =
    String


type ShareVisibility
    = SharePrivate
    | SharePublic


type alias AccessRuleUuid =
    String


type alias AccessRuleAccessTo =
    String


type alias AccessRuleAccessKey =
    String


type AccessRuleAccessLevel
    = RO
    | RW
    | UnsupportedAccessLevel String


type AccessRuleAccessType
    = CephX
    | UnsupportedAccessType String


type AccessRuleState
    = QueuedToApply
    | Applying
    | Active
    | AccessRuleError
    | QueuedToDeny
    | Denying


type alias ExportLocationUuid =
    String


stringToShareStatus : String -> ShareStatus
stringToShareStatus str =
    case str of
        "creating" ->
            ShareCreating

        "creating_from_snapshot" ->
            ShareCreatingFromSnapshot

        "deleting" ->
            ShareDeleting

        "deleted" ->
            ShareDeleted

        "error" ->
            ShareError

        "error_deleting" ->
            ShareErrorDeleting

        "available" ->
            ShareAvailable

        "inactive" ->
            ShareInactive

        "manage_starting" ->
            ShareManageStarting

        "manage_error" ->
            ShareManageError

        "unmanage_starting" ->
            ShareUnmanageStarting

        "unmanaged" ->
            ShareUnmanaged

        "unmanage_error" ->
            ShareUnmanageError

        "extending" ->
            ShareExtending

        "extending_error" ->
            ShareExtendingError

        "shrinking" ->
            ShareShrinking

        "shrinking_error" ->
            ShareShrinkingError

        "shrinking_possible_data_loss_error" ->
            ShareShrinkingPossibleDataLossError

        "migrating" ->
            ShareMigrating

        "migrating_to" ->
            ShareMigratingTo

        "replication_change" ->
            ShareReplicationChange

        "share_reverting" ->
            ShareReverting

        "share_reverting_error" ->
            ShareRevertingError

        "awaiting_transfer" ->
            ShareAwaitingTransfer

        _ ->
            ShareError


shareStatusToString : ShareStatus -> String
shareStatusToString shareStatus =
    case shareStatus of
        ShareCreating ->
            "Creating"

        ShareCreatingFromSnapshot ->
            "Creating from snapshot"

        ShareDeleted ->
            "Deleted"

        ShareError ->
            "Error"

        ShareDeleting ->
            "Deleting"

        ShareErrorDeleting ->
            "Error deleting"

        ShareAvailable ->
            "Available"

        ShareInactive ->
            "Inactive"

        ShareManageStarting ->
            "Manage starting"

        ShareManageError ->
            "Manage error"

        ShareUnmanageStarting ->
            "Unmanage starting"

        ShareUnmanageError ->
            "Unmanage error"

        ShareUnmanaged ->
            "Unmanaged"

        ShareAwaitingTransfer ->
            "AwaitingTransfer"

        ShareExtending ->
            "Extending"

        ShareExtendingError ->
            "Extending error"

        ShareShrinking ->
            "Shrinking"

        ShareShrinkingError ->
            "Shrinking error"

        ShareShrinkingPossibleDataLossError ->
            "Possibile data loss error"

        ShareMigrating ->
            "Migrating"

        ShareMigratingTo ->
            "Migrating to"

        ShareReplicationChange ->
            "Replication change"

        ShareReverting ->
            "Reverting"

        ShareRevertingError ->
            "Reverting error"


boolToShareVisibility : Bool -> ShareVisibility
boolToShareVisibility isPublic =
    if isPublic then
        SharePublic

    else
        SharePrivate


shareVisibilityToString : ShareVisibility -> String
shareVisibilityToString visibility =
    case visibility of
        SharePrivate ->
            "Private"

        SharePublic ->
            "Public"


stringToShareProtocol : String -> ShareProtocol
stringToShareProtocol str =
    case String.toUpper str of
        "CEPHFS" ->
            CephFS

        _ ->
            UnsupportedShareProtocol str


shareProtocolToString : ShareProtocol -> String
shareProtocolToString shareProto =
    case shareProto of
        CephFS ->
            "CephFS"

        UnsupportedShareProtocol str ->
            str


defaultShareTypeNameForProtocol : ShareProtocol -> ShareTypeName
defaultShareTypeNameForProtocol shareProto =
    case shareProto of
        CephFS ->
            -- Note: Exosphere expects this convention.
            --       https://docs.openstack.org/manila/latest/configuration/shared-file-systems/drivers/cephfs_driver.html#create-cephfs-native-share
            "cephfsnativetype"

        UnsupportedShareProtocol str ->
            str


type alias CreateShareRequest =
    { name : ShareName
    , description : ShareDescription
    , size : ShareSize
    , protocol : ShareProtocol
    , shareType : ShareTypeName
    , metadata : Dict.Dict String String
    }


type alias CreateAccessRuleRequest =
    { shareUuid : ShareUuid
    , accessLevel : AccessRuleAccessLevel
    , accessType : AccessRuleAccessType
    , accessTo : AccessRuleAccessTo
    }


stringToAccessRuleAccessLevel : String -> AccessRuleAccessLevel
stringToAccessRuleAccessLevel str =
    case String.toLower str of
        "ro" ->
            RO

        "rw" ->
            RW

        _ ->
            UnsupportedAccessLevel str


accessRuleAccessLevelToHumanString : AccessRuleAccessLevel -> String
accessRuleAccessLevelToHumanString accessLevel =
    case accessLevel of
        RO ->
            "read-only"

        RW ->
            "read-write"

        UnsupportedAccessLevel str ->
            str


accessRuleAccessLevelToApiString : AccessRuleAccessLevel -> String
accessRuleAccessLevelToApiString accessLevel =
    case accessLevel of
        RO ->
            "ro"

        RW ->
            "rw"

        UnsupportedAccessLevel str ->
            str


stringToAccessRuleAccessType : String -> AccessRuleAccessType
stringToAccessRuleAccessType str =
    case String.toUpper str of
        "CEPHX" ->
            CephX

        _ ->
            UnsupportedAccessType str


accessRuleAccessTypeToString : AccessRuleAccessType -> String
accessRuleAccessTypeToString accessType =
    case accessType of
        CephX ->
            "CephX"

        UnsupportedAccessType str ->
            str


stringToAccessRuleState : String -> AccessRuleState
stringToAccessRuleState str =
    case String.toLower str of
        "queued_to_apply" ->
            QueuedToApply

        "applying" ->
            Applying

        "active" ->
            Active

        "queued_to_deny" ->
            QueuedToDeny

        "denying" ->
            Denying

        "error" ->
            AccessRuleError

        _ ->
            AccessRuleError


accessRuleStateToString : AccessRuleState -> String
accessRuleStateToString state =
    case state of
        QueuedToApply ->
            "Queued to apply"

        Applying ->
            "Applying"

        Active ->
            "Active"

        QueuedToDeny ->
            "Queued to deny"

        Denying ->
            "Denying"

        AccessRuleError ->
            "Error"

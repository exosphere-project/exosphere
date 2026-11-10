module Tests.Fixtures exposing (project)

{-| Shared test data.
-}

import Dict
import Helpers.RemoteDataPlusPlus as RDPP
import Time
import Types.Project exposing (Project, ProjectSecret(..))


{-| A project with nothing loaded yet.
-}
project : Project
project =
    { secret = NoProjectSecret
    , auth =
        { catalog = []
        , project = { name = "cloud-riders", uuid = "project-uuid" }
        , projectDomain = { name = "Default", uuid = "default" }
        , user = { name = "leia", uuid = "user-uuid" }
        , userDomain = { name = "Default", uuid = "default" }
        , expiresAt = Time.millisToPosix 0
        , tokenValue = "token"
        }
    , region = Nothing
    , endpoints =
        { cinder = "https://openstack.example/cinder"
        , glance = "https://openstack.example/glance"
        , keystone = "https://openstack.example/keystone/v3"
        , manila = Nothing
        , nova = "https://openstack.example/nova"
        , neutron = "https://openstack.example/neutron"
        , placement = Nothing
        , jetstream2Accounting = Nothing
        , designate = Nothing
        , swift = Nothing
        , s3 = Nothing
        }
    , description = Nothing
    , images = RDPP.empty
    , servers = RDPP.empty
    , serverEvents = Dict.empty
    , serverExoActions = Dict.empty
    , serverSecurityGroups = Dict.empty
    , serverVolumeAttachments = Dict.empty
    , serverVolumeActions = Dict.empty
    , serverActionRequestQueue = Dict.empty
    , shares = RDPP.empty
    , shareAccessRules = Dict.empty
    , shareExportLocations = Dict.empty
    , shareTypes = RDPP.empty
    , objectStorageContainers = RDPP.empty
    , objectStorageListings = Dict.empty
    , objectStorageContainerMetadata = Dict.empty
    , ec2Credentials = RDPP.empty
    , objectStorageUploads = []
    , flavors = RDPP.empty
    , keypairs = RDPP.empty
    , volumes = RDPP.empty
    , volumeSnapshots = RDPP.empty
    , networks = RDPP.empty
    , autoAllocatedNetworkUuid = RDPP.empty
    , floatingIps = RDPP.empty
    , dnsRecordSets = RDPP.empty
    , ports = RDPP.empty
    , securityGroups = RDPP.empty
    , securityGroupActions = Dict.empty
    , registeredLimits = RDPP.empty
    , projectLimits = RDPP.empty
    , projectUsages = RDPP.empty
    , computeQuota = RDPP.empty
    , volumeQuota = RDPP.empty
    , networkQuota = RDPP.empty
    , shareQuota = RDPP.empty
    , serverImages = []
    , jetstream2Allocations = RDPP.empty
    , knownUsernames = Dict.empty
    }

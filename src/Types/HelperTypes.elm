module Types.HelperTypes exposing
    ( CloudSpecificConfig
    , CloudSpecificConfigMap
    , CreateServerPageModel
    , CustomResource
    , DefaultLoginView(..)
    , DnsZoneConfig
    , FlavorGroup
    , FlavorGroupTitle
    , FloatingIpAssignmentStatus(..)
    , FloatingIpOption(..)
    , FloatingIpReuseOption(..)
    , Headers
    , Hostname
    , HttpRequestMethod(..)
    , IPv4AddressPublicRoutability(..)
    , InstanceType
    , InstanceTypeImageFilters
    , InstanceTypeVersion
    , KeystoneHostname
    , LinkCopy
    , ListQuery
    , Localization
    , MetadataFilter
    , OpenIdConnectLoginConfig
    , Passphrase
    , ProjectIdentifier
    , SelectedFlavor(..)
    , SentryConfig
    , ServerResourceQtys
    , SupportableItemType(..)
    , TokenRequestOrigin(..)
    , UnscopedProvider
    , UnscopedProviderProject
    , UnscopedProviderRegion
    , Url
    , UrlParams
    , UrlPath
    , UserAppProxyConfig
    , UserAppProxyHostname
    , Uuid
    , WindowSize
    )

import Dict exposing (Dict)
import Helpers.RemoteDataPlusPlus as RDPP
import OpenStack.ServerActions exposing (ServerActionName)
import OpenStack.Types as OSTypes
import Style.Widgets.NumericTextInput.Types exposing (NumericTextInput)
import Types.Error exposing (HttpErrorWithBody)
import Types.StatusPage exposing (StatusPageConfig)
import Url.Builder



{- Primitive types -}


type alias Url =
    String


type alias Hostname =
    String


type alias UserAppProxyHostname =
    Hostname


type alias KeystoneHostname =
    Hostname


type alias Uuid =
    String


{-| A data list's search text and filter selections as its page URL carries them: each filter's
selected values under the filter's own key. A filter left at its default is absent, and a filter
deliberately emptied holds a single empty value, so the two stay distinguishable.
-}
type alias ListQuery =
    { search : String
    , filters : Dict String (List String)
    }


type alias ProjectIdentifier =
    -- We use this when referencing a Project in a Msg (or otherwise passing through the runtime)
    { projectUuid : Uuid
    , regionId : Maybe OSTypes.RegionId
    }


type alias Passphrase =
    String


type alias Headers =
    List ( String, String )


type alias UrlPath =
    List String


type alias UrlParams =
    List Url.Builder.QueryParameter


type HttpRequestMethod
    = Get
    | Head
    | Patch
    | Post
    | Put
    | Delete


{-| Why a scoped auth token was asked for. The two arrive at the same place and read alike, but
one is something the user just did and can be answered on screen, while the other happens on a
timer behind whatever the user is doing and has to stay quiet.
-}
type TokenRequestOrigin
    = UserLogin
    | CredentialFileLogin
    | TokenRefresh



{- Helper types for SharedModel -}


type DefaultLoginView
    = DefaultLoginOpenstack
    | DefaultLoginOpenIdConnect


type alias Localization =
    { openstackWithOwnKeystone : String
    , openstackSharingKeystoneWithAnother : String
    , unitOfTenancy : String
    , maxResourcesPerProject : String
    , pkiPublicKeyForSsh : String
    , virtualComputer : String
    , virtualComputerHardwareConfig : String
    , cloudInitData : String
    , commandDrivenTextInterface : String
    , staticRepresentationOfBlockDeviceContents : String
    , blockDevice : String
    , share : String
    , objectStoreContainer : String
    , objectStoreObject : String
    , accessRule : String
    , exportLocation : String
    , nonFloatingIpAddress : String
    , floatingIpAddress : String
    , publiclyRoutableIpAddress : String
    , securityGroup : String
    , graphicalDesktopEnvironment : String
    , hostname : String
    , credential : String
    }


type alias WindowSize =
    { width : Int
    , height : Int
    }


type alias SentryConfig =
    { dsnPublicKey : String
    , dsnHost : String
    , dsnProjectId : String
    , releaseVersion : String
    , environmentName : String
    }


type alias UserAppProxyConfig =
    { regionId : Maybe OSTypes.RegionId
    , hostname : UserAppProxyHostname
    }


type alias DnsZoneConfig =
    { regionId : Maybe OSTypes.RegionId
    , zone : String
    }


type alias MetadataFilter =
    { filterKey : String
    , filterValue : String
    }


type alias CloudSpecificConfig =
    { friendlyName : String
    , userAppProxy : Maybe (List UserAppProxyConfig)
    , dnsZones : Maybe (List DnsZoneConfig)
    , imageExcludeFilter : Maybe MetadataFilter
    , featuredImageNamePrefix : Maybe String
    , instanceTypes : List InstanceType
    , flavorGroups : List FlavorGroup
    , customResources : List CustomResource
    , securityGroups : Maybe (Dict.Dict String OSTypes.SecurityGroupTemplate)
    , desktopMessage : Maybe String
    , statusPage : Maybe StatusPageConfig
    }


type alias CloudSpecificConfigMap =
    Dict KeystoneHostname CloudSpecificConfig


type alias InstanceType =
    { friendlyName : String
    , description : String
    , logo : Url
    , versions : List InstanceTypeVersion
    }


type alias InstanceTypeVersion =
    { friendlyName : String
    , isPrimary : Bool
    , imageFilters : InstanceTypeImageFilters
    , restrictFlavorIds : Maybe (List OSTypes.FlavorId)
    }


type alias InstanceTypeImageFilters =
    { nameFilter : Maybe String
    , uuidFilter : Maybe OSTypes.ImageUuid
    , visibilityFilter : Maybe OSTypes.ImageVisibility
    , osDistroFilter : Maybe String
    , osVersionFilter : Maybe String
    , metadataFilter : Maybe MetadataFilter
    }


type alias FlavorGroup =
    { matchOn : String
    , title : FlavorGroupTitle
    , description : Maybe String
    , disallowedActions : List ServerActionName
    }


type alias FlavorGroupTitle =
    String


type alias CustomResource =
    { resource : String
    , friendlyName : String
    , alias : Maybe String
    }


type alias UnscopedProvider =
    { authUrl : OSTypes.KeystoneUrl
    , token : OSTypes.UnscopedAuthToken
    , projectsAvailable : RDPP.RemoteDataPlusPlus HttpErrorWithBody (List UnscopedProviderProject)
    , regionsAvailable : RDPP.RemoteDataPlusPlus HttpErrorWithBody (List UnscopedProviderRegion)
    }


type alias UnscopedProviderProject =
    { project : OSTypes.NameAndUuid
    , description : Maybe String
    , domainId : Uuid
    , enabled : Bool
    }


type alias UnscopedProviderRegion =
    OSTypes.Region


type alias OpenIdConnectLoginConfig =
    { keystoneAuthUrl : String
    , webssoUrl : String
    , oidcLoginIcon : String
    , oidcLoginButtonLabel : String
    , oidcLoginButtonDescription : String
    }


type alias ServerResourceQtys =
    { cores : Int
    , vgpus : Maybe Int
    , ramGb : Int
    , rootDiskGb : Maybe Int
    }



{- Helpers for IP addresses -}


type IPv4AddressPublicRoutability
    = PrivateRfc1918Space
    | PublicNonRfc1918Space


type
    FloatingIpOption
    -- Wait to see if server gets a fixed IP in publicly routable space
    = Automatic
      -- Use a floating IP as soon as we are able to do so
    | UseFloatingIp FloatingIpReuseOption FloatingIpAssignmentStatus
    | DoNotUseFloatingIp


type FloatingIpReuseOption
    = CreateNewFloatingIp
    | UseExistingFloatingIp OSTypes.IpAddressUuid


type FloatingIpAssignmentStatus
    = Unknown
      -- We need an active server with a port and an external network before we can assign a floating IP address
    | WaitingForResources
    | Attemptable
    | AttemptedWaiting



{- Stuff that should move somewhere else -}


type SupportableItemType
    = SupportableProject
    | SupportableImage
    | SupportableSecurityGroup
    | SupportableServer
    | SupportableShare
    | SupportableVolume


type SelectedFlavor
    = DefaultFlavorSelection
    | WithSelectedFlavor OSTypes.Flavor


{-| The outcome of copying a link to the clipboard. `requested` is the link the page asked to copy, so the
page can show the outcome only while that is still the link it would copy; `text` is the link as the
browser wrote it to the clipboard, or would have.
-}
type alias LinkCopy =
    { requested : String
    , text : String
    , copied : Bool
    }


type alias CreateServerPageModel =
    { serverName : String
    , imageUuid : OSTypes.ImageUuid
    , imageName : String
    , restrictFlavorIds : Maybe (List OSTypes.FlavorId)
    , count : Int
    , selectedFlavor : SelectedFlavor
    , volSizeTextInput : Maybe NumericTextInput
    , rootDiskChosen : Bool -- Until the user picks a root disk option, the form picks one for them
    , userDataTemplate : String
    , networkUuid : Maybe OSTypes.NetworkUuid
    , showAdvancedOptions : Bool
    , keypairName : Maybe String
    , keypairChosen : Bool -- True once the page URL or the user chose a key, even None
    , uploadedKeypairName : Maybe OSTypes.KeypairName -- A key just uploaded on the way here, to confirm; kept out of the URL
    , securityGroupUuid : Maybe OSTypes.SecurityGroupUuid
    , securityGroupFromUrl : Bool -- True once the page URL chose a security group, so the form shows its picker
    , deployGuacamole : Maybe Bool -- Nothing when cloud doesn't support Guacamole
    , deployDesktopEnvironment : Bool
    , installOperatingSystemUpdates : Bool
    , floatingIpCreationOption : FloatingIpOption
    , includeWorkflow : Bool
    , workflowInputRepository : String
    , workflowInputReference : String
    , workflowInputPath : String
    , workflowInputIsValid : Maybe Bool
    , injectOpenStackCredentials : Bool
    , showFormInvalidToggleTip : Bool
    , createServerAttempted : Bool
    , randomServerName : String
    , requestedFlavorId : Maybe OSTypes.FlavorId
    , defaultFormFields : Dict String String
    , urlWrite : Int -- Counts form changes, so only the last of a burst writes the page URL
    , linkCopy : Maybe LinkCopy -- The last Copy form link outcome, shown while the form still makes that link
    }

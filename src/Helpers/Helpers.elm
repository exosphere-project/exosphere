module Helpers.Helpers exposing
    ( alwaysRegex
    , appVersionUpdateBanner
    , automaticFloatingIpChosen
    , automaticFloatingIpOption
    , currentAppVersion
    , decodeFloatingIpOption
    , floatingIpRefusalSettlesAutomatic
    , getNewFloatingIpOption
    , hiddenActionContexts
    , httpErrorToString
    , httpErrorWithBodyToString
    , ipv4AddressInRfc1918Space
    , isAppUpdateAvailable
    , latestAppVersion
    , lookupUsername
    , naiveUuidParser
    , newServerMetadata
    , newServerNetworkOptions
    , objectStorageTileVisible
    , parseConsoleLogForWorkflowToken
    , pipelineCmd
    , renderUserDataTemplate
    , sanitizeHostname
    , serverCreatorName
    , serverFromThisExoClient
    , serverLessThanThisOld
    , serverOrigin
    , serverResourceQtys
    , serviceCatalogToEndpoints
    , sharedExternalNetworkOptions
    , specialActionContexts
    , stringIsUuidOrDefault
    , stripTimeSinceBootFromLogLine
    )

-- Many functions which get and set things in the data model have been moved from here to GetterSetters.elm.
-- Getter/setter functions that remain here are too "smart" (too much business logic) for GetterSetters.elm.

import Dict
import Helpers.Credentials as Credentials
import Helpers.ExoSetupStatus
import Helpers.GetterSetters as GetterSetters
import Helpers.RemoteDataPlusPlus as RDPP
import Helpers.String exposing (formatStringTemplate)
import Http
import Json.Decode as Decode
import Json.Encode
import List.Extra
import Maybe.Extra
import OpenStack.Error
import OpenStack.Types as OSTypes
import Parser exposing ((|.))
import Regex
import Time
import Types.Banner exposing (Banner)
import Types.Error
import Types.Guacamole as GuacTypes
import Types.HelperTypes as HelperTypes
    exposing
        ( FloatingIpAssignmentStatus(..)
        , FloatingIpOption(..)
        , FloatingIpReuseOption(..)
        )
import Types.Project exposing (Endpoints, Project)
import Types.Server
    exposing
        ( ExoServerVersion
        , ExoSetupStatus(..)
        , NewServerNetworkOptions(..)
        , Server
        , ServerFromExoProps
        , ServerOrigin(..)
        )
import Types.SharedModel exposing (SharedModel)
import Types.SharedMsg exposing (SharedMsg)
import Types.Workflow
    exposing
        ( CustomWorkflowAuthToken
        , CustomWorkflowSource
        , ServerCustomWorkflowStatus(..)
        )
import UUID


alwaysRegex : String -> Regex.Regex
alwaysRegex regexStr =
    Regex.fromString regexStr |> Maybe.withDefault Regex.never


stringIsUuidOrDefault : String -> Bool
stringIsUuidOrDefault str =
    -- We accept some login fields from user (e.g. Keystone domains) that could be a name or a UUID.
    -- Further, OpenStack treats "default" as a special case that can be passed in UUID fields.
    -- This function helps functions like Rest.requestAuthToken specify the right JSON field (name or ID).
    let
        stringIsUuid =
            let
                strNoHyphens =
                    String.filter (\c -> c /= '-') str

                isValidHex : Char -> Bool
                isValidHex c =
                    String.any (\h -> c == h) "0123456789abcdefABCDEF"

                isValidLength =
                    String.length strNoHyphens == 32
            in
            String.all isValidHex strNoHyphens && isValidLength

        stringIsDefault =
            str == "default"
    in
    stringIsUuid || stringIsDefault


naiveUuidParser : Parser.Parser HelperTypes.Uuid
naiveUuidParser =
    -- Looks for any combination of hex digits and hyphens
    let
        isUuidChar c =
            Char.isHexDigit c || c == '-'
    in
    Parser.getChompedString <|
        Parser.succeed identity
            |. Parser.chompWhile isUuidChar


{-| Sanitize a hostname

Implementation to match <https://opendev.org/openstack/nova/src/commit/326a41b3b3e3d8ff8b2518f252615dd48930ec46/nova/utils.py#L356>

-}
sanitizeHostname : String -> Maybe String
sanitizeHostname name =
    let
        truncate_hostname =
            String.left 63
    in
    name
        |> truncate_hostname
        -- convert spaces underscores and periods to hyphens
        --- "this. is a test" -> "this--is-a-test"
        |> Regex.replace (alwaysRegex "[ _\\.]") (always "-")
        -- Remove non-latin characters
        |> Regex.replace (alwaysRegex "[^\\w.-]+") (always "")
        |> String.toLower
        -- Remove leading hyphens and periods
        |> Regex.replace (alwaysRegex "^[.-]+") (always "")
        -- Remove trailing hyphens and peroids
        |> Regex.replace (alwaysRegex "[.-]+$") (always "")
        -- If the name is empty and we have a default, use that
        |> (\s ->
                if String.isEmpty s then
                    Nothing

                else
                    Just s
           )


serviceCatalogToEndpoints : OSTypes.ServiceCatalog -> Maybe OSTypes.RegionId -> Result String Endpoints
serviceCatalogToEndpoints catalog maybeRegionId =
    let
        getService =
            GetterSetters.getServicePublicUrl catalog maybeRegionId

        -- Future optimization, use a real URL parser
        novaUrlWithMicroversionSupport : String -> String
        novaUrlWithMicroversionSupport url =
            url
                |> String.replace "/v2/" "/v2.1/"
                |> String.replace "/v2.0/" "/v2.1/"

        endpoints =
            [ -- block-storage is Cinder's official type; volumev3 goes first so clouds listing both behave as before
              ( "cinder", Maybe.Extra.or (getService "volumev3") (getService "block-storage") )
            , ( "glance", getService "image" )
            , ( "keystone", getService "identity" )
            , ( "manila", getService "sharev2" )
            , ( "nova", getService "compute" |> Maybe.map novaUrlWithMicroversionSupport )
            , ( "neutron", getService "network" )
            , ( "placement", getService "placement" )
            , ( "jetstream2Accounting", getService "accounting" )
            , ( "designate", getService "dns" )
            , ( "swift", getService "object-store" )
            , ( "s3", getService "s3" )
            ]

        missingServiceName service =
            case service of
                ( name, Nothing ) ->
                    Just name

                _ ->
                    Nothing
    in
    case
        List.map Tuple.second endpoints
    of
        [ Just cinderUrl, Just glanceUrl, Just keystoneUrl, maybeManilaUrl, Just novaUrl, Just neutronUrl, maybePlacementUrl, maybeJetstream2AccountingUrl, maybeDesignateUrl, maybeSwiftUrl, maybeS3Url ] ->
            Ok <| Endpoints cinderUrl glanceUrl keystoneUrl maybeManilaUrl novaUrl neutronUrl maybePlacementUrl maybeJetstream2AccountingUrl maybeDesignateUrl maybeSwiftUrl maybeS3Url

        _ ->
            Err <|
                "Could not locate URL(s) in service catalog for the following service(s): "
                    ++ (endpoints
                            |> List.filterMap missingServiceName
                            |> String.join ", "
                       )


{-| Object Storage is visible only behind the feature flag and a Swift endpoint.
-}
objectStorageTileVisible : Bool -> Maybe HelperTypes.Url -> Bool
objectStorageTileVisible experimentalFeaturesEnabled maybeSwiftUrl =
    experimentalFeaturesEnabled && maybeSwiftUrl /= Nothing


encodeFloatingIpOption : FloatingIpOption -> List ( String, Json.Encode.Value )
encodeFloatingIpOption option =
    case option of
        UseFloatingIp reuseOption _ ->
            let
                reuseOptionStr =
                    case reuseOption of
                        CreateNewFloatingIp ->
                            "create"

                        UseExistingFloatingIp floatingIpUuid ->
                            floatingIpUuid
            in
            [ ( "exoFloatingIpOption", Json.Encode.string "useFloatingIp" )
            , ( "exoFloatingIpReuseOption", Json.Encode.string reuseOptionStr )
            ]

        Automatic ->
            [ ( "exoFloatingIpOption", Json.Encode.string "automatic" )
            ]

        DoNotUseFloatingIp ->
            [ ( "exoFloatingIpOption", Json.Encode.string "doNotUseFloatingIp" )
            ]


decodeFloatingIpOption : OSTypes.ServerDetails -> FloatingIpOption
decodeFloatingIpOption serverDetails =
    let
        maybeFloatingIpOptionStr =
            serverDetails.metadata
                |> List.Extra.find (\i -> i.key == "exoFloatingIpOption")
                |> Maybe.map .value
    in
    case maybeFloatingIpOptionStr of
        Nothing ->
            DoNotUseFloatingIp

        Just floatingIpOptionStr ->
            case floatingIpOptionStr of
                "useFloatingIp" ->
                    let
                        maybeReuseOptionStr =
                            serverDetails.metadata
                                |> List.Extra.find (\i -> i.key == "exoFloatingIpReuseOption")
                                |> Maybe.map .value
                    in
                    case maybeReuseOptionStr of
                        Nothing ->
                            UseFloatingIp CreateNewFloatingIp Unknown

                        Just reuseOptionStr ->
                            if reuseOptionStr == "create" then
                                UseFloatingIp CreateNewFloatingIp Unknown

                            else
                                UseFloatingIp (UseExistingFloatingIp reuseOptionStr) Unknown

                "automatic" ->
                    Automatic

                "doNotUseFloatingIp" ->
                    DoNotUseFloatingIp

                _ ->
                    Automatic


getNewFloatingIpOption : Project -> OSTypes.Server -> FloatingIpOption -> FloatingIpOption
getNewFloatingIpOption project osServer floatingIpOption =
    let
        hasFloatingIp =
            GetterSetters.getServerFloatingIps project osServer.uuid
                |> List.isEmpty
                |> not
    in
    if hasFloatingIp then
        DoNotUseFloatingIp

    else
        let
            hasPort =
                GetterSetters.getServerPorts project osServer.uuid
                    |> List.isEmpty
                    |> not

            isDoneBuilding =
                osServer.details.openstackStatus /= OSTypes.ServerBuild
        in
        case floatingIpOption of
            Automatic ->
                if isDoneBuilding && hasPort then
                    let
                        networks =
                            RDPP.withDefault [] project.networks
                    in
                    GetterSetters.getServerPorts project osServer.uuid
                        |> List.concatMap
                            (\port_ ->
                                List.map
                                    (\ip -> ( ip, List.Extra.find (\network -> network.uuid == port_.networkUuid) networks ))
                                    port_.fixedIps
                            )
                        |> automaticFloatingIpOption (RDPP.withDefault [] project.ports)

                else
                    Automatic

            UseFloatingIp reuseOption status ->
                if List.member status [ Unknown, WaitingForResources ] then
                    if isDoneBuilding && hasPort then
                        UseFloatingIp reuseOption Attemptable

                    else
                        UseFloatingIp reuseOption WaitingForResources

                else
                    UseFloatingIp reuseOption status

            DoNotUseFloatingIp ->
                -- This is a terminal state
                DoNotUseFloatingIp


{-| Decide the Automatic floating IP option from a server's fixed IPs, each with the network it is on if known, and the ports the project can see.

A server with an address on an external network gets no floating IP, since Neutron can only attach one to a port behind a router, and an external network's subnet isn't expected to have one. Otherwise, a server with only private addresses gets a floating IP. A public address is assumed reachable as it is, so the server gets none, except on a network that is neither shared nor external and has a router interface port. That combination is assumed to mean the public-range subnet sits behind the project's router, as on Infomaniak's auto-allocated network, so the server gets one. When the router's interface port isn't visible to the project, for example on a router an admin owns, a public address gets no floating IP. While the network of a public address is unknown, keep waiting.

-}
automaticFloatingIpOption : List OSTypes.Port -> List ( OSTypes.IpAddressValue, Maybe OSTypes.Network ) -> FloatingIpOption
automaticFloatingIpOption projectPorts fixedIps =
    let
        publicAddressNetworks =
            fixedIps
                |> List.filter (\( ip, _ ) -> ipv4AddressInRfc1918Space ip == Ok HelperTypes.PublicNonRfc1918Space)
                |> List.map Tuple.second

        -- Any router interface on the network counts, but Neutron needs one on the address's own IPv4 subnet
        -- (`get_router_for_floatingip` in neutron/db/l3_db.py). On a network whose router serves only another
        -- subnet, Neutron refuses the floating IP with ExternalGatewayForFloatingIPNotFound, and Automatic then
        -- settles on no floating IP. Matching by subnet would be exact, but on Infomaniak the only router port the
        -- project sees is on the network's IPv6 subnet, so it would miss the network this check was made for.
        hasRouterInterface network =
            List.any
                (\port_ ->
                    (port_.networkUuid == network.uuid)
                        && List.member port_.deviceOwner
                            [ "network:router_interface"
                            , "network:router_interface_distributed"
                            , "network:ha_router_replicated_interface"
                            ]
                )
                projectPorts

        reachableWithoutFloatingIp maybeNetwork =
            case maybeNetwork of
                Just network ->
                    network.isShared || network.isExternal || not (hasRouterInterface network)

                Nothing ->
                    False

        onExternalNetwork ( _, maybeNetwork ) =
            Maybe.map .isExternal maybeNetwork == Just True
    in
    if List.any onExternalNetwork fixedIps || List.any reachableWithoutFloatingIp publicAddressNetworks then
        DoNotUseFloatingIp

    else if List.member Nothing publicAddressNetworks then
        Automatic

    else
        UseFloatingIp CreateNewFloatingIp Attemptable


{-| Whether the user chose the Automatic floating IP option for a server, as its `exoFloatingIpOption` metadata records
it. The option in the model can't tell: polling the server resolves Automatic once its ports and networks load, which
can happen before Exosphere asks Neutron for the floating IP.
-}
automaticFloatingIpChosen : OSTypes.ServerDetails -> Bool
automaticFloatingIpChosen serverDetails =
    decodeFloatingIpOption serverDetails == Automatic


{-| Whether Neutron's refusal of a floating IP that Automatic asked for settles Automatic on none, logged instead of
shown. Only when Neutron found no router from the port's subnet to the external network, and the server has a public
IPv4 address, which Automatic otherwise takes as reachable without a floating IP. A server with only private addresses
keeps the error: a router may connect its subnet to another external network than the one Exosphere picked, and without
a floating IP nobody can reach it.
-}
floatingIpRefusalSettlesAutomatic : Bool -> List OSTypes.IpAddressValue -> Types.Error.HttpErrorWithBody -> Bool
floatingIpRefusalSettlesAutomatic byAutomatic fixedIps httpError =
    byAutomatic
        && OpenStack.Error.isExternalGatewayForFloatingIpNotFound httpError
        && List.any isGlobalIpv4Address fixedIps


{-| An IPv4 address outside RFC 1918's private ranges and also outside the other ranges the internet doesn't route to:
the shared address space for carrier-grade NAT (100.64.0.0/10, RFC 6598), link-local (169.254.0.0/16) and loopback
(127.0.0.0/8).
-}
isGlobalIpv4Address : OSTypes.IpAddressValue -> Bool
isGlobalIpv4Address ipValue =
    case List.map String.toInt (String.split "." ipValue) of
        [ Just octet1, Just octet2, Just _, Just _ ] ->
            (ipv4AddressInRfc1918Space ipValue == Ok HelperTypes.PublicNonRfc1918Space)
                && not (octet1 == 100 && 64 <= octet2 && octet2 <= 127)
                && not (octet1 == 169 && octet2 == 254)
                && (octet1 /= 127)

        _ ->
            False


ipv4AddressInRfc1918Space : OSTypes.IpAddressValue -> Result String HelperTypes.IPv4AddressPublicRoutability
ipv4AddressInRfc1918Space ipValue =
    let
        octets =
            String.split "." ipValue
    in
    case List.map String.toInt octets of
        [ Just octet1, Just octet2, Just _, Just _ ] ->
            if
                (octet1 == 10)
                    || (octet1 == 172 && (16 <= octet2 && octet2 <= 31))
                    || (octet1 == 192 && octet2 == 168)
            then
                Ok HelperTypes.PrivateRfc1918Space

            else
                Ok HelperTypes.PublicNonRfc1918Space

        _ ->
            Err "Could not parse IPv4 address, it may be IPv6?"


renderUserDataTemplate :
    Project
    -> String
    -> Maybe String
    -> Bool
    -> Bool
    -> Maybe CustomWorkflowSource
    -> Bool
    -> String
    -> String
    -> Bool
    -> String
renderUserDataTemplate project userDataTemplate maybeKeypairName deployGuacamole deployDesktopEnvironment maybeCustomWorkflowSource installOperatingSystemUpdates instanceConfigMgtRepoUrl instanceConfigMgtRepoCheckout injectOpenStackCredentials =
    -- Configure cloud-init user data based on user's choice for SSH keypair and Guacamole
    let
        getPublicKeyFromKeypairName : String -> Maybe String
        getPublicKeyFromKeypairName keypairName =
            project.keypairs
                |> RDPP.withDefault []
                |> List.Extra.find (\kp -> kp.name == keypairName)
                |> Maybe.map .publicKey

        authorizedKeysYaml : String
        authorizedKeysYaml =
            case maybeKeypairName |> Maybe.andThen getPublicKeyFromKeypairName of
                Just key ->
                    "\n    ssh-authorized-keys:\n      - " ++ key ++ "\n"

                Nothing ->
                    "\n"

        ansibleExtraVars : String
        ansibleExtraVars =
            -- JSON format is required to pass boolean values to Ansible as extra vars at runtime
            -- I'm so sorry... doing by hand because Elm Json.Encode doesn't insert enough double quotes
            String.concat
                [ """{\\"guac_enabled\\":"""
                , if deployGuacamole then
                    "true"

                  else
                    "false"
                , """,\\"gui_enabled\\":"""
                , if deployDesktopEnvironment then
                    "true"

                  else
                    "false"
                , case maybeCustomWorkflowSource of
                    Nothing ->
                        ""

                    Just customWorkflowSource ->
                        """,\\"workflow_source_repository\\":"""
                            ++ """\\\""""
                            ++ customWorkflowSource.repository
                            ++ """\\\""""
                            ++ (if customWorkflowSource.reference /= "" then
                                    """,\\"workflow_repo_version\\":""" ++ """\\\"""" ++ customWorkflowSource.reference ++ """\\\""""

                                else
                                    ""
                               )
                , """}"""
                ]

        installOperatingSystemUpatesYaml : String
        installOperatingSystemUpatesYaml =
            if installOperatingSystemUpdates then
                "true"

            else
                "false"
    in
    [ ( "{ssh-authorized-keys}\n", authorizedKeysYaml )
    , ( "{ansible-extra-vars}", ansibleExtraVars )
    , ( "{install-os-updates}", installOperatingSystemUpatesYaml )
    , ( "{instance-config-mgt-repo-url}", instanceConfigMgtRepoUrl )
    , ( "{instance-config-mgt-repo-checkout}", instanceConfigMgtRepoCheckout )
    , ( "{openstack-credential-write-files}"
      , if injectOpenStackCredentials then
            Credentials.getOpenStackCredentialWriteFilesYaml project

        else
            ""
      )
    ]
        |> formatStringTemplate userDataTemplate


newServerMetadata : ExoServerVersion -> UUID.UUID -> Bool -> Bool -> String -> FloatingIpOption -> Maybe CustomWorkflowSource -> List ( String, Json.Encode.Value )
newServerMetadata exoServerVersion exoClientUuid deployGuacamole deployDesktopEnvironment exoCreatorUsername floatingIpCreationOption maybeCustomWorkflowSource =
    let
        guacMetadata =
            if deployGuacamole then
                [ ( "exoGuac"
                  , Json.Encode.string <|
                        Json.Encode.encode 0 <|
                            Json.Encode.object
                                [ ( "v", Json.Encode.int 1 )
                                , ( "ssh", Json.Encode.bool True )
                                , ( "vnc", Json.Encode.bool deployDesktopEnvironment )
                                ]
                  )
                ]

            else
                []
    in
    List.concat
        [ guacMetadata
        , [ ( "exoServerVersion"
            , Json.Encode.string (String.fromInt exoServerVersion)
            )
          , ( "exoClientUuid"
            , Json.Encode.string (UUID.toString exoClientUuid)
            )
          , ( "exoCreatorUsername"
            , Json.Encode.string exoCreatorUsername
            )
          , ( "exoSetup"
            , Json.Encode.string <|
                Helpers.ExoSetupStatus.encodeMetadataItem ExoSetupWaiting Nothing
            )
          ]
        , encodeFloatingIpOption floatingIpCreationOption
        , Maybe.map encodeCustomWorkflowSource maybeCustomWorkflowSource |> Maybe.withDefault []
        ]


newServerNetworkOptions : Project -> NewServerNetworkOptions
newServerNetworkOptions project =
    {- When creating a new server, make a reasonable choice of project network, if we can. -}
    case ( project.autoAllocatedNetworkUuid.data, project.autoAllocatedNetworkUuid.refreshStatus ) of
        -- Prefer auto-allocated network topology that we get/create
        ( RDPP.DoHave netUuid _, _ ) ->
            AutoSelectedNetwork netUuid

        ( RDPP.DontHave, RDPP.Loading ) ->
            NetworksLoading

        ( RDPP.DontHave, RDPP.NotLoading Nothing ) ->
            -- We haven't gotten auto-allocated network yet, say "loading" anyway
            NetworksLoading

        ( RDPP.DontHave, RDPP.NotLoading (Just ( autoAllocationError, _ )) ) ->
            -- auto-allocation API call failed, so look through list of networks
            let
                projectNets =
                    -- Filter on networks that are status ACTIVE, adminStateUp, and not external
                    case project.networks.data of
                        RDPP.DoHave networks _ ->
                            networks
                                |> List.filter (\n -> n.status == "ACTIVE")
                                |> List.filter (\n -> n.adminStateUp)
                                |> List.filter (\n -> n.isExternal == False)

                        RDPP.DontHave ->
                            []

                maybeProjectNameNet =
                    projectNets
                        |> List.Extra.find
                            (\n ->
                                String.contains
                                    (String.toLower project.auth.project.name)
                                    (String.toLower n.name)
                            )
            in
            projectNets
                |> List.Extra.find (\n -> n.name == "auto_allocated_network")
                |> Maybe.map (.uuid >> AutoSelectedNetwork)
                |> Maybe.withDefault
                    (maybeProjectNameNet
                        |> Maybe.map (.uuid >> AutoSelectedNetwork)
                        |> Maybe.withDefault
                            (case ( project.networks.refreshStatus, projectNets ) of
                                ( RDPP.Loading, _ ) ->
                                    NetworksLoading

                                ( RDPP.NotLoading _, [] ) ->
                                    sharedExternalNetworkOptions autoAllocationError (RDPP.withDefault [] project.networks)

                                ( RDPP.NotLoading _, _ :: _ ) ->
                                    ManualNetworkSelection
                            )
                    )


{-| Last resort when a project has no network of its own: a network that is both external and shared.

Some clouds, like OVH, attach instances directly to such a network and give them public addresses. It is used
only when Neutron answered the auto-allocation request by saying auto-allocation isn't available here, so a
transient failure never puts a new instance on a cloud's public network.

-}
sharedExternalNetworkOptions : Types.Error.HttpErrorWithBody -> List OSTypes.Network -> NewServerNetworkOptions
sharedExternalNetworkOptions autoAllocationError networks =
    if autoAllocationUnavailable autoAllocationError then
        case
            networks
                |> List.filter (\n -> n.status == "ACTIVE" && n.adminStateUp && n.isExternal && n.isShared)
        of
            [] ->
                NoneAvailable

            [ network ] ->
                AutoSelectedNetwork network.uuid

            _ :: _ :: _ ->
                ManualNetworkSelection

    else
        NoneAvailable


{-| Whether Neutron's answer to an auto-allocation request means auto-allocation isn't available on this cloud.
Neutron's auto-allocation service (neutron/services/auto\_allocate/) answers 409 when the cloud has no default
external network or can't build the topology (`AutoAllocationFailure` is a `Conflict`), 404 when policy hides
the topology, and 400 for a field it doesn't recognise. A cloud without the extension has no such URL, which
also answers 404. A 5xx, a network error or a timeout says nothing about the cloud, so it doesn't count.
-}
autoAllocationUnavailable : Types.Error.HttpErrorWithBody -> Bool
autoAllocationUnavailable { error } =
    List.member error [ Http.BadStatus 400, Http.BadStatus 404, Http.BadStatus 409 ]


customWorkflowPropsDecoder : Decode.Decoder CustomWorkflowSource
customWorkflowPropsDecoder =
    Decode.map3
        CustomWorkflowSource
        (Decode.field "repo" Decode.string)
        (Decode.field "ref" Decode.string)
        (Decode.field "path" Decode.string)


guacamolePropsDecoder : Decode.Decoder GuacTypes.LaunchedWithGuacProps
guacamolePropsDecoder =
    Decode.map3
        GuacTypes.LaunchedWithGuacProps
        (Decode.field "ssh" Decode.bool)
        (Decode.field "vnc" Decode.bool)
        (Decode.succeed RDPP.empty)


serverOrigin : OSTypes.ServerDetails -> ServerOrigin
serverOrigin serverDetails =
    let
        maybeDecodedVersion =
            serverDetails.metadata
                |> List.Extra.find (\i -> i.key == "exoServerVersion")
                |> Maybe.map .value
                |> Maybe.andThen String.toInt

        version0 =
            serverDetails.metadata
                |> List.any (\i -> i.key == "exouserPassword")

        exoServerVersion =
            case ( maybeDecodedVersion, version0 ) of
                ( Just v, _ ) ->
                    Just v

                ( Nothing, True ) ->
                    Just 0

                ( Nothing, False ) ->
                    Nothing
    in
    case exoServerVersion of
        Just v ->
            let
                ( exoSetupStatus, exoSetupTimestamp ) =
                    List.Extra.find (\i -> i.key == "exoSetup") serverDetails.metadata
                        |> Maybe.map .value
                        |> Maybe.map Helpers.ExoSetupStatus.decodeExoSetupJson
                        |> Maybe.withDefault ( ExoSetupUnknown, Nothing )

                exoSetupStatusRDPP =
                    RDPP.RemoteDataPlusPlus (RDPP.DoHave ( exoSetupStatus, exoSetupTimestamp ) (Time.millisToPosix 0)) (RDPP.NotLoading Nothing)

                guacamoleStatus =
                    case
                        List.Extra.find (\i -> i.key == "exoGuac") serverDetails.metadata
                    of
                        Nothing ->
                            GuacTypes.NotLaunchedWithGuacamole

                        Just item ->
                            case Decode.decodeString guacamolePropsDecoder item.value of
                                Ok launchedWithGuacProps ->
                                    GuacTypes.LaunchedWithGuacamole launchedWithGuacProps

                                Err _ ->
                                    GuacTypes.NotLaunchedWithGuacamole

                customWorkflowStatus =
                    case
                        List.Extra.find (\i -> i.key == "exoCustomWorkflow") serverDetails.metadata
                    of
                        Nothing ->
                            NotLaunchedWithCustomWorkflow

                        Just item ->
                            case Decode.decodeString customWorkflowPropsDecoder item.value of
                                Ok launchedWithCustomWorkflowPropsProps ->
                                    LaunchedWithCustomWorkflow
                                        { source = launchedWithCustomWorkflowPropsProps
                                        , authToken = RDPP.empty
                                        }

                                Err _ ->
                                    NotLaunchedWithCustomWorkflow

                creatorName =
                    serverDetails.metadata
                        |> List.Extra.find (\i -> i.key == "exoCreatorUsername")
                        |> Maybe.map .value
            in
            ServerFromExo <|
                ServerFromExoProps v exoSetupStatusRDPP RDPP.empty guacamoleStatus customWorkflowStatus creatorName

        Nothing ->
            ServerNotFromExo


serverCreatorName : Project -> Server -> String
serverCreatorName project server =
    Maybe.Extra.or
        (lookupUsername project server.osProps.details.userUuid)
        (case server.exoProps.serverOrigin of
            ServerFromExo exoOriginProps ->
                exoOriginProps.exoCreatorUsername

            _ ->
                Nothing
        )
        |> Maybe.withDefault "unknown user"


lookupUsername : Project -> OSTypes.UserUuid -> Maybe String
lookupUsername project userUuid =
    Dict.get userUuid project.knownUsernames


encodeCustomWorkflowSource : CustomWorkflowSource -> List ( String, Json.Encode.Value )
encodeCustomWorkflowSource customWorkflowSource =
    [ ( "exoCustomWorkflow"
      , Json.Encode.string <|
            Json.Encode.encode 0 <|
                Json.Encode.object
                    [ ( "v", Json.Encode.int 1 )
                    , ( "repo", Json.Encode.string customWorkflowSource.repository )
                    , ( "ref", Json.Encode.string customWorkflowSource.reference )
                    , ( "path", Json.Encode.string customWorkflowSource.path )
                    ]
      )
    ]


stripTimeSinceBootFromLogLine : String -> String
stripTimeSinceBootFromLogLine line =
    -- Remove everything before first open curly brace
    -- This accommodates lines written to /dev/kmsg which begin with, e.g., `[ 2915.727779]`
    case String.indices "{" line |> List.head of
        Just index ->
            String.dropLeft index line

        Nothing ->
            line


parseConsoleLogForWorkflowToken : String -> Maybe CustomWorkflowAuthToken
parseConsoleLogForWorkflowToken consoleLog =
    let
        loglines =
            String.split "\n" consoleLog

        decodedData =
            loglines
                |> List.map stripTimeSinceBootFromLogLine
                |> List.filterMap
                    (\l -> Decode.decodeString workflowTokenDecoder l |> Result.toMaybe)
    in
    List.reverse decodedData
        |> List.head


workflowTokenDecoder : Decode.Decoder CustomWorkflowAuthToken
workflowTokenDecoder =
    Decode.field
        "exoWorkflowToken"
        Decode.string


serverFromThisExoClient : UUID.UUID -> Server -> Bool
serverFromThisExoClient clientUuid server =
    -- Determine if server was created by this Exosphere client
    List.member (OSTypes.MetadataItem "exoClientUuid" (UUID.toString clientUuid)) server.osProps.details.metadata


serverLessThanThisOld : Server -> Time.Posix -> Int -> Bool
serverLessThanThisOld server currentTime maxServerAgeMillis =
    let
        curTimeMillis =
            Time.posixToMillis currentTime
    in
    (curTimeMillis - Time.posixToMillis server.osProps.details.created) < maxServerAgeMillis


serverResourceQtys : Project -> OSTypes.Flavor -> Server -> HelperTypes.ServerResourceQtys
serverResourceQtys project flavor server =
    { cores = flavor.vcpu
    , vgpus =
        -- Matching on `resources{group}:VGPU` per
        -- https://docs.openstack.org/nova/ussuri/configuration/extra-specs.html#resources
        flavor.extra_specs
            |> List.filter (\{ key } -> String.startsWith "resources" key && String.endsWith ":VGPU" key)
            |> List.head
            |> Maybe.map .value
            |> Maybe.andThen String.toInt
    , ramGb = flavor.ram_mb // 1024
    , rootDiskGb =
        case GetterSetters.getBootVolume project server.osProps.uuid of
            Just backingVolume ->
                Just backingVolume.size

            Nothing ->
                if flavor.disk_root > 0 then
                    Just flavor.disk_root

                else
                    Nothing
    }


{-| This one helps string functions together in Rest.ApiModelHelpers and other places
-}
pipelineCmd : (SharedModel -> ( SharedModel, Cmd SharedMsg )) -> ( SharedModel, Cmd SharedMsg ) -> ( SharedModel, Cmd SharedMsg )
pipelineCmd fn ( model, cmd ) =
    let
        ( newModel, newCmd ) =
            fn model
    in
    ( newModel, Cmd.batch [ cmd, newCmd ] )


httpErrorWithBodyToString : Types.Error.HttpErrorWithBody -> String
httpErrorWithBodyToString errorWithBody =
    httpErrorToString errorWithBody.error


httpErrorToString : Http.Error -> String
httpErrorToString httpError =
    case httpError of
        Http.BadUrl url ->
            "BadUrl: " ++ url

        Http.Timeout ->
            "Timeout"

        Http.NetworkError ->
            "NetworkError"

        Http.BadStatus int ->
            "BadStatus: " ++ String.fromInt int

        Http.BadBody string ->
            "BadBody: " ++ string


hiddenActionContexts : List String
hiddenActionContexts =
    [ specialActionContexts.networkConnectivity ]


specialActionContexts : { networkConnectivity : String }
specialActionContexts =
    { networkConnectivity = "check network connectivity" }


appVersionUpdateBanner : SharedModel -> Banner
appVersionUpdateBanner model =
    { message = "A new version of Exosphere is available (" ++ latestAppVersion model ++ "). Please refresh your browser to update."
    , level = Types.Banner.BannerInfo
    , startsAt = Nothing
    , endsAt = Nothing
    , id = Nothing
    }


isAppUpdateAvailable : SharedModel -> Bool
isAppUpdateAvailable model =
    case model.latestVersion.data of
        RDPP.DoHave latest _ ->
            case ( model.version, latest.version ) of
                -- If we know both versions & they don't match, show the update alert.
                ( Just mv, Just lv ) ->
                    not <| mv == lv

                _ ->
                    False

        _ ->
            False


latestAppVersion : SharedModel -> String
latestAppVersion model =
    RDPP.toMaybe model.latestVersion
        |> Maybe.map .version
        |> Maybe.withDefault model.version
        |> Maybe.withDefault "latest"


currentAppVersion : SharedModel -> String
currentAppVersion model =
    model.version |> Maybe.withDefault "latest"

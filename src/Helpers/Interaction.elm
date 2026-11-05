module Helpers.Interaction exposing (getLaunchedWithGaucamoleProps, guacTokenErrorStatus, interactionDetails, interactionStatus, interactionStatusWordColor, setupDoneOverIpv6)

import Element
import FeatherIcons as Icons
import Helpers.Cidr as Cidr
import Helpers.GetterSetters as GetterSetters
import Helpers.Helpers as Helpers
import Helpers.Image
import Helpers.RemoteDataPlusPlus as RDPP
import Helpers.String
import Helpers.Url as UrlHelpers
import Http
import OpenStack.Types as OSTypes
import Route
import Style.Helpers as SH
import Style.Types
import Style.Widgets.Icon as Icon
import Time
import Types.Guacamole as GuacTypes exposing (LaunchedWithGuacProps, ServerGuacamoleStatus(..))
import Types.HelperTypes exposing (Localization, UserAppProxyHostname)
import Types.Interaction as ITypes
import Types.Project exposing (Project)
import Types.Server exposing (ExoSetupStatus(..), Server, ServerFromExoProps, ServerOrigin(..))
import Types.Workflow exposing (ServerCustomWorkflowStatus(..))
import Url
import Url.Builder
import View.Types


interactionStatus : Project -> Server -> ITypes.Interaction -> View.Types.Context -> Time.Posix -> Maybe UserAppProxyHostname -> ITypes.InteractionStatus
interactionStatus project server interaction context currentTime tlsReverseProxyHostname =
    let
        maybeProxyDestinationIp : Maybe OSTypes.IpAddressValue
        maybeProxyDestinationIp =
            GetterSetters.getServerProxyDestinationIp project server.osProps.uuid

        guac : GuacType -> ITypes.InteractionStatus
        guac guacType =
            case server.exoProps.serverOrigin of
                ServerNotFromExo ->
                    ITypes.Unavailable <|
                        String.join
                            " "
                            [ context.localization.virtualComputer
                                |> Helpers.String.toTitleCase
                            , "not launched from Exosphere"
                            ]

                ServerFromExo exoOriginProps ->
                    serverFromExoGuacStatus
                        project
                        server
                        context
                        currentTime
                        tlsReverseProxyHostname
                        maybeProxyDestinationIp
                        exoOriginProps
                        guacType

        showInteraction =
            case interaction of
                ITypes.GuacTerminal ->
                    guac Terminal

                ITypes.GuacDesktop ->
                    guac Desktop

                ITypes.NativeSSH ->
                    let
                        maybeFloatingIpAddress : Maybe OSTypes.IpAddressValue
                        maybeFloatingIpAddress =
                            GetterSetters.getServerFloatingIps project server.osProps.uuid
                                |> List.map .address
                                |> List.head
                    in
                    case maybeFloatingIpAddress of
                        Nothing ->
                            let
                                maybeFixedIpv6Address =
                                    GetterSetters.getServerFixedIps project server.osProps.uuid
                                        |> List.filter (\ip -> Cidr.isValidIPv6 ip)
                                        |> List.head
                            in
                            case maybeFixedIpv6Address of
                                Just ipv6Address ->
                                    ITypes.Ready <| "exouser@" ++ ipv6Address

                                Nothing ->
                                    ITypes.Unavailable <|
                                        String.join " "
                                            [ context.localization.virtualComputer
                                                |> Helpers.String.toTitleCase
                                            , "does not have"
                                            , Helpers.String.indefiniteArticle context.localization.floatingIpAddress
                                            , context.localization.floatingIpAddress
                                            ]

                        Just floatingIp ->
                            case server.exoProps.serverOrigin of
                                ServerFromExo _ ->
                                    ITypes.Ready <| "exouser@" ++ floatingIp

                                ServerNotFromExo ->
                                    let
                                        maybeUsername =
                                            GetterSetters.imageLookup project server.osProps.details.imageUuid
                                                |> Maybe.andThen (\image -> Helpers.Image.guessOsDefaultUsername image.osDistro image.osVersion)

                                        usernameAt =
                                            case maybeUsername of
                                                Just username ->
                                                    username ++ "@"

                                                Nothing ->
                                                    ""
                                    in
                                    ITypes.Warn
                                        (usernameAt ++ floatingIp)
                                        (String.join " "
                                            [ "Exosphere did not configure SSH for this"
                                            , context.localization.virtualComputer
                                            , "so the username and"
                                            , context.localization.credential |> Helpers.String.pluralize
                                            , "are unknown."
                                            ]
                                        )

                ITypes.Console ->
                    case ( server.osProps.consoleUrl.data, server.osProps.consoleUrl.refreshStatus ) of
                        ( RDPP.DoHave consoleUrl _, _ ) ->
                            ITypes.Ready consoleUrl

                        ( _, RDPP.NotLoading Nothing ) ->
                            ITypes.Unavailable "Console URL is not queried yet"

                        ( _, RDPP.Loading ) ->
                            ITypes.Loading

                        ( _, RDPP.NotLoading (Just ( err, _ )) ) ->
                            ITypes.Error ("Exosphere requested a console URL and got the following error: " ++ Helpers.httpErrorToString err.error)

                ITypes.ConsoleLog ->
                    ITypes.Ready <|
                        Route.toUrl context.urlPathPrefix <|
                            Route.ProjectRoute (GetterSetters.projectIdentifier project) <|
                                Route.ServerConsoleLog server.osProps.uuid

                ITypes.CustomWorkflow ->
                    if context.experimentalFeaturesEnabled then
                        case server.exoProps.serverOrigin of
                            ServerNotFromExo ->
                                ITypes.Unavailable <|
                                    String.join
                                        " "
                                        [ context.localization.virtualComputer
                                            |> Helpers.String.toTitleCase
                                        , "not launched from Exosphere"
                                        ]

                            ServerFromExo exoOriginProps ->
                                customWorkflowfInteractionStatus project server context currentTime tlsReverseProxyHostname exoOriginProps maybeProxyDestinationIp

                    else
                        ITypes.Hidden
    in
    case server.osProps.details.openstackStatus of
        OSTypes.ServerBuild ->
            ITypes.Unavailable <|
                String.join " "
                    [ context.localization.virtualComputer
                        |> Helpers.String.toTitleCase
                    , "is still building"
                    ]

        OSTypes.ServerActive ->
            showInteraction

        OSTypes.ServerVerifyResize ->
            showInteraction

        _ ->
            ITypes.Unavailable <|
                String.join " "
                    [ context.localization.virtualComputer
                        |> Helpers.String.toTitleCase
                    , "is not active"
                    ]


interactionStatusWordColor : Style.Types.ExoPalette -> ITypes.InteractionStatus -> ( String, Element.Color )
interactionStatusWordColor palette status =
    case status of
        ITypes.Unavailable _ ->
            ( "Unavailable", SH.toElementColor palette.muted.default )

        ITypes.Loading ->
            ( "Loading", SH.toElementColor palette.info.default )

        ITypes.Ready _ ->
            ( "Ready", SH.toElementColor palette.success.default )

        ITypes.Warn _ _ ->
            ( "Warning", SH.toElementColor palette.warning.default )

        ITypes.Error _ ->
            ( "Error", SH.toElementColor palette.danger.default )

        ITypes.Hidden ->
            ( "Hidden", SH.toElementColor palette.muted.default )


interactionDetails : ITypes.Interaction -> View.Types.Context -> ITypes.InteractionDetails msg
interactionDetails interaction context =
    case interaction of
        ITypes.GuacTerminal ->
            ITypes.InteractionDetails
                (context.localization.commandDrivenTextInterface
                    |> Helpers.String.toTitleCase
                )
                (String.join " "
                    [ "Get"
                    , Helpers.String.indefiniteArticle context.localization.commandDrivenTextInterface
                    , context.localization.commandDrivenTextInterface
                    , "session to your"
                    , context.localization.virtualComputer ++ "."
                    , "Pro tip, press Ctrl+Alt+Shift inside the"
                    , context.localization.commandDrivenTextInterface
                    , "window to show a graphical file upload/download tool!"
                    ]
                )
                (\size -> Icon.sizedFeatherIcon (toFloat size) Icons.terminal)
                ITypes.UrlInteraction

        ITypes.GuacDesktop ->
            ITypes.InteractionDetails
                (Helpers.String.toTitleCase context.localization.graphicalDesktopEnvironment)
                (String.concat
                    [ "Interact with your "
                    , context.localization.virtualComputer
                    , "'s desktop environment"
                    ]
                )
                (\size -> Icon.sizedFeatherIcon (toFloat size) Icons.monitor)
                ITypes.UrlInteraction

        ITypes.NativeSSH ->
            ITypes.InteractionDetails
                "Native SSH"
                "Advanced feature: use your computer's native SSH client to get a command-line session with extra capabilities"
                (\size -> Icon.sizedFeatherIcon (toFloat size) Icons.terminal)
                ITypes.TextInteraction

        ITypes.Console ->
            ITypes.InteractionDetails
                "Console"
                (String.join " "
                    [ "Advanced feature: Launching the console is like connecting a screen, mouse, and keyboard to your"
                    , context.localization.virtualComputer
                    , "(useful for troubleshooting if the Web " ++ Helpers.String.toTitleCase context.localization.commandDrivenTextInterface ++ " isn't working)"
                    ]
                )
                Icon.console
                ITypes.UrlInteraction

        ITypes.ConsoleLog ->
            ITypes.InteractionDetails
                "Console Log"
                (String.join " "
                    [ "View console log for your"
                    , context.localization.virtualComputer
                    , "(useful for troubleshooting to see boot messages or if the Web " ++ Helpers.String.toTitleCase context.localization.commandDrivenTextInterface ++ " isn't working)"
                    ]
                )
                (\size -> Icon.sizedFeatherIcon (toFloat size) Icons.fileText)
                ITypes.NavigateInteraction

        ITypes.CustomWorkflow ->
            ITypes.InteractionDetails
                "Workflow"
                (String.join " "
                    [ "Access the workflow launched with this"
                    , context.localization.virtualComputer
                    ]
                )
                (\size -> Icon.sizedFeatherIcon (toFloat size) Icons.codesandbox)
                ITypes.UrlInteraction


mostRecentServerEvent : Project -> Server -> Maybe OSTypes.ServerEvent
mostRecentServerEvent project server =
    GetterSetters.getServerEvents project server.osProps.uuid
        |> RDPP.withDefault []
        -- Ignore server events which don't cause a power cycle
        |> List.filter
            (\event ->
                [ "lock", "unlock", {- @nonlocalized -} "image" ]
                    |> List.map (\action -> action == event.action)
                    |> List.any identity
                    |> not
            )
        -- Look for the most recent server event
        |> List.sortBy (\event -> Time.posixToMillis event.startTime)
        |> List.reverse
        |> List.head


isServerEventAfterThreshold : Time.Posix -> Int -> OSTypes.ServerEvent -> Bool
isServerEventAfterThreshold currentTime thresholdMilli event =
    Time.posixToMillis event.startTime > (Time.posixToMillis currentTime - thresholdMilli)


hasRecentServerEvent : Project -> Server -> Time.Posix -> Bool
hasRecentServerEvent project server currentTime =
    let
        fortyMinMillis =
            1000 * 60 * 40

        newServer =
            Helpers.serverLessThanThisOld server currentTime fortyMinMillis
    in
    mostRecentServerEvent project server
        |> Maybe.map (isServerEventAfterThreshold currentTime fortyMinMillis)
        |> Maybe.withDefault newServer


customWorkflowfInteractionStatus :
    Project
    -> Server
    -> View.Types.Context
    -> Time.Posix
    -> Maybe UserAppProxyHostname
    -> ServerFromExoProps
    -> Maybe OSTypes.IpAddressValue
    -> ITypes.InteractionStatus
customWorkflowfInteractionStatus project server context currentTime tlsReverseProxyHostname exoOriginProps maybeDestinationIp =
    case exoOriginProps.customWorkflowStatus of
        NotLaunchedWithCustomWorkflow ->
            -- Either exoOriginProps.exoServerVersion < 3, or instance was deployed without a workflow
            ITypes.Hidden

        LaunchedWithCustomWorkflow customWorkflow ->
            case customWorkflow.authToken.data of
                RDPP.DoHave token _ ->
                    case ( tlsReverseProxyHostname, maybeDestinationIp ) of
                        ( Just proxyHostname, Just destinationIp ) ->
                            ITypes.Ready <|
                                UrlHelpers.buildProxyUrl
                                    proxyHostname
                                    destinationIp
                                    8888
                                    Url.Http
                                    [ customWorkflow.source.path ]
                                    [ Url.Builder.string "token" token ]

                        ( Nothing, _ ) ->
                            ITypes.Unavailable "Cannot find TLS-terminating reverse proxy server"

                        ( _, Nothing ) ->
                            ITypes.Unavailable <|
                                String.join " "
                                    [ context.localization.virtualComputer
                                        |> Helpers.String.toTitleCase
                                    , "does not have"
                                    , Helpers.String.indefiniteArticle context.localization.floatingIpAddress
                                    , context.localization.floatingIpAddress
                                    ]

                RDPP.DontHave ->
                    if hasRecentServerEvent project server currentTime then
                        ITypes.Unavailable <|
                            String.join " "
                                [ context.localization.virtualComputer
                                    |> Helpers.String.toTitleCase
                                , "is still booting or the workflow is still deploying, check back in a few minutes"
                                ]

                    else
                        case ( tlsReverseProxyHostname, maybeDestinationIp ) of
                            ( Nothing, _ ) ->
                                ITypes.Error "Cannot find TLS-terminating reverse proxy server"

                            ( _, Nothing ) ->
                                ITypes.Error <|
                                    String.join " "
                                        [ context.localization.virtualComputer
                                            |> Helpers.String.toTitleCase
                                        , "does not have"
                                        , Helpers.String.indefiniteArticle context.localization.floatingIpAddress
                                        , context.localization.floatingIpAddress
                                        ]

                            ( Just _, Just _ ) ->
                                case customWorkflow.authToken.refreshStatus of
                                    RDPP.Loading ->
                                        ITypes.Loading

                                    RDPP.NotLoading maybeErrorTuple ->
                                        -- If deployment is complete but we can't get a token, show error to user
                                        case maybeErrorTuple of
                                            Nothing ->
                                                -- This is a slight misrepresentation; we haven't requested
                                                -- a token yet but orchestration code will make request soon
                                                ITypes.Loading

                                            Just ( httpErrorWithBody, _ ) ->
                                                ITypes.Error
                                                    ("Exosphere tried to get the console log for the "
                                                        ++ Helpers.String.toTitleCase context.localization.virtualComputer
                                                        ++ " and received this error: "
                                                        ++ Helpers.httpErrorWithBodyToString httpErrorWithBody
                                                    )


serverFromExoGuacStatus :
    Project
    -> Server
    -> View.Types.Context
    -> Time.Posix
    -> Maybe UserAppProxyHostname
    -> Maybe OSTypes.IpAddressValue
    -> ServerFromExoProps
    -> GuacType
    -> ITypes.InteractionStatus
serverFromExoGuacStatus project server context currentTime tlsReverseProxyHostname maybeDestinationIp exoOriginProps guacType =
    case exoOriginProps.guacamoleStatus of
        GuacTypes.NotLaunchedWithGuacamole ->
            if exoOriginProps.exoServerVersion < 3 then
                ITypes.Unavailable <|
                    String.join " "
                        [ context.localization.virtualComputer
                            |> Helpers.String.toTitleCase
                        , "was created with an older version of Exosphere"
                        ]

            else
                ITypes.Unavailable <|
                    String.join " "
                        [ context.localization.virtualComputer
                            |> Helpers.String.toTitleCase
                        , "was deployed with Guacamole support de-selected"
                        ]

        GuacTypes.LaunchedWithGuacamole guacProps ->
            if not guacProps.vncSupported && (guacType == Desktop) then
                ITypes.Unavailable <|
                    String.join " "
                        [ context.localization.graphicalDesktopEnvironment
                            |> Helpers.String.toTitleCase
                        , "was not enabled when"
                        , context.localization.virtualComputer
                            |> Helpers.String.toTitleCase
                        , "was deployed"
                        ]

            else
                case guacProps.authToken.data of
                    RDPP.DoHave token _ ->
                        case ( tlsReverseProxyHostname, maybeDestinationIp ) of
                            ( Just proxyHostname, Just destinationIp ) ->
                                let
                                    guacUpstreamPort =
                                        49528

                                    connectionStringBase64 =
                                        -- Per https://sourceforge.net/p/guacamole/discussion/1110834/thread/fb609070/
                                        case guacType of
                                            Terminal ->
                                                -- printf 'shell\0c\0default' | base64
                                                "c2hlbGwAYwBkZWZhdWx0"

                                            Desktop ->
                                                -- printf 'desktop\0c\0default' | base64
                                                "ZGVza3RvcABjAGRlZmF1bHQ="
                                in
                                ITypes.Ready <|
                                    UrlHelpers.buildProxyUrl
                                        proxyHostname
                                        destinationIp
                                        guacUpstreamPort
                                        Url.Http
                                        [ "guacamole", "#", "client", connectionStringBase64 ]
                                        [ Url.Builder.string "token" token ]

                            ( Nothing, _ ) ->
                                ITypes.Unavailable "Cannot find TLS-terminating reverse proxy server"

                            ( _, Nothing ) ->
                                ITypes.Unavailable <|
                                    String.join " "
                                        [ context.localization.virtualComputer
                                            |> Helpers.String.toTitleCase
                                        , "does not have"
                                        , Helpers.String.indefiniteArticle context.localization.floatingIpAddress
                                        , context.localization.floatingIpAddress
                                        ]

                    RDPP.DontHave ->
                        if hasRecentServerEvent project server currentTime && not (setupDoneOverIpv6 maybeDestinationIp exoOriginProps.exoSetupStatus.data) then
                            ITypes.Unavailable <|
                                String.join " "
                                    [ context.localization.virtualComputer
                                        |> Helpers.String.toTitleCase
                                    , "is still booting or Guacamole is still deploying, check back in a few minutes"
                                    ]

                        else
                            case
                                ( tlsReverseProxyHostname
                                , maybeDestinationIp
                                , GetterSetters.getServerExouserPassphrase server.osProps.details
                                )
                            of
                                ( Nothing, _, _ ) ->
                                    ITypes.Error "Cannot find TLS-terminating reverse proxy server"

                                ( _, Nothing, _ ) ->
                                    ITypes.Error <|
                                        String.join " "
                                            [ context.localization.virtualComputer
                                                |> Helpers.String.toTitleCase
                                            , "does not have"
                                            , Helpers.String.indefiniteArticle context.localization.floatingIpAddress
                                            , context.localization.floatingIpAddress
                                            ]

                                ( _, _, Nothing ) ->
                                    ITypes.Error <|
                                        String.join " "
                                            [ "Cannot find"
                                            , context.localization.virtualComputer
                                            , "passphrase to authenticate"
                                            ]

                                ( Just _, Just destinationIp, Just _ ) ->
                                    case guacProps.authToken.refreshStatus of
                                        RDPP.Loading ->
                                            ITypes.Loading

                                        RDPP.NotLoading maybeErrorTuple ->
                                            -- If deployment is complete but we can't get a token, show error to user
                                            case maybeErrorTuple of
                                                Nothing ->
                                                    -- This is a slight misrepresentation; we haven't requested
                                                    -- a token yet but orchestration code will make request soon
                                                    ITypes.Loading

                                                Just ( httpError, _ ) ->
                                                    guacTokenErrorStatus context.localization destinationIp httpError


{-| Whether Guacamole is reached over IPv6 on an instance that has finished its setup. Guacamole is
running by then, so waiting will not fix a token request that keeps failing.
-}
setupDoneOverIpv6 : Maybe OSTypes.IpAddressValue -> RDPP.Haveness ( ExoSetupStatus, Maybe Time.Posix ) -> Bool
setupDoneOverIpv6 maybeDestinationIp exoSetupStatus =
    case ( maybeDestinationIp, exoSetupStatus ) of
        ( Just destinationIp, RDPP.DoHave ( ExoSetupComplete, _ ) _ ) ->
            Cidr.isValidIPv6 destinationIp

        _ ->
            False


{-| Status to show when the Guacamole token request failed. An IPv6 destination means the instance has no
floating IP, so the proxy reaches Guacamole at the instance's IPv6 address. Not every security group allows
that, such as one a user made, or a cloud's default whose incoming rules cover only IPv4, so when the proxy
could not reach the instance, explain that instead of showing the raw error. Any other error, such as
Guacamole rejecting the passphrase, is shown as it is, because a floating IP or a security group rule would
not fix it.
-}
guacTokenErrorStatus : Localization -> OSTypes.IpAddressValue -> Http.Error -> ITypes.InteractionStatus
guacTokenErrorStatus localization destinationIp httpError =
    if Cidr.isValidIPv6 destinationIp && proxyCouldNotReachInstance httpError then
        ITypes.Unavailable <|
            String.join " "
                [ localization.virtualComputer
                    |> Helpers.String.toTitleCase
                , "does not have"
                , Helpers.String.indefiniteArticle localization.floatingIpAddress
                , localization.floatingIpAddress ++ ", and the proxy could not reach it over IPv6. Assign"
                , Helpers.String.indefiniteArticle localization.floatingIpAddress
                , localization.floatingIpAddress ++ ", or allow port 49528 over IPv6 in its"
                , localization.securityGroup ++ "."
                ]

    else
        ITypes.Error
            ("Exosphere tried to authenticate to the Guacamole API, and received this error: "
                ++ Helpers.httpErrorToString httpError
            )


{-| Whether a request through the proxy failed before reaching the instance, rather than the instance
answering with an error. A security group drops traffic it does not allow, so the proxy's connection hangs
and the request times out. Nginx answers 502 Bad Gateway when the upstream connection fails, and 504 Gateway
Timeout when it times out. A 502 can also be a refused connection, such as Guacamole not listening yet after a
reboot, where the advice does not fit, but it is counted for a proxy with no route to the IPv6 address, which
a floating IP does fix. A network error is the browser getting no usable response at all.
-}
proxyCouldNotReachInstance : Http.Error -> Bool
proxyCouldNotReachInstance httpError =
    case httpError of
        Http.Timeout ->
            True

        Http.NetworkError ->
            True

        Http.BadStatus status ->
            status == 502 || status == 504

        Http.BadUrl _ ->
            False

        Http.BadBody _ ->
            False


type GuacType
    = Terminal
    | Desktop


getLaunchedWithGaucamoleProps : Server -> Maybe LaunchedWithGuacProps
getLaunchedWithGaucamoleProps server =
    case server.exoProps.serverOrigin of
        ServerFromExo serverFromExo ->
            case serverFromExo.guacamoleStatus of
                LaunchedWithGuacamole props ->
                    Just props

                _ ->
                    Nothing

        _ ->
            Nothing

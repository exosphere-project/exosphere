module Tests.Helpers.Helpers exposing (automaticFloatingIpOptionSuite, floatingIpRefusalSuite, hostnameSuite, ipv4AddressInRfc1918SpaceSuite, sharedExternalNetworkOptionsSuite, stringIsUuidOrDefaultSuite)

import Expect
import Helpers.Helpers as Helpers
import Http
import OpenStack.Types as OSTypes
import Test exposing (Test, describe, test)
import Time
import Types.HelperTypes
    exposing
        ( FloatingIpAssignmentStatus(..)
        , FloatingIpOption(..)
        , FloatingIpReuseOption(..)
        , IPv4AddressPublicRoutability(..)
        )
import Types.Server exposing (NewServerNetworkOptions(..))


stringIsUuidOrDefaultSuite : Test
stringIsUuidOrDefaultSuite =
    describe "The Helpers.stringIsUuidOrDefault function"
        [ test "accepts a valid UUID" <|
            \_ ->
                Expect.equal True (Helpers.stringIsUuidOrDefault "deadbeef-dead-dead-dead-beefbeefbeef")
        , test "accepts a valid UUID with no hyphens" <|
            \_ ->
                Expect.equal True (Helpers.stringIsUuidOrDefault "deadbeefdeaddeaddeadbeefbeefbeef")
        , test "accepts a UUID but with too many hyphens (we are forgiving here?)" <|
            \_ ->
                Expect.equal True (Helpers.stringIsUuidOrDefault "deadbe-ef-dead-dead-dead-beefbeef-bee-f")
        , test "rejects a UUID that is too short" <|
            \_ ->
                Expect.equal False (Helpers.stringIsUuidOrDefault "deadbeef-dead-dead-dead-beefbeefbee")
        , test "rejects a UUID with invalid characters" <|
            \_ ->
                Expect.equal False (Helpers.stringIsUuidOrDefault "deadbeef-dead-dead-dead-beefbeefbees")
        , test "rejects a non-uuid" <|
            \_ ->
                Expect.equal False (Helpers.stringIsUuidOrDefault "gesnodulator")
        , test "Accepts 'default'" <|
            \_ ->
                Expect.equal True (Helpers.stringIsUuidOrDefault "default")
        , test "Rejects 'Default' (note upper case)" <|
            \_ ->
                Expect.equal False (Helpers.stringIsUuidOrDefault "Default")
        ]


{-| A port of OpenStack Nova's utils.sanitize\_hostname test suite
-}
hostnameSuite : Test
hostnameSuite =
    let
        testCases : List ( String, Maybe String )
        testCases =
            [ ( "的myamazinghostname", Just "myamazinghostname" )
            , ( "....test.example.com...", Just "test-example-com" )
            , ( "----my-amazing-hostname---", Just "my-amazing-hostname" )
            , ( " a b c ", Just "a-b-c" )
            , ( "的hello", Just "hello" )
            , ( "(#@&$!(@*--#&91)(__=+--test-host.example!!.com-0+"
              , Just "91----test-host-example-com-0"
              )
            , ( "<}\u{001F}h\u{0010}e\u{0008}l\u{0002}l\u{0005}o\u{0012}!{>"
              , Just "hello"
              )
            , ( "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
              , Just "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
              )
            , ( "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-a"
              , Just "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
              )
            , ( "的", Nothing )
            , ( "---...", Nothing )
            ]
    in
    describe "Sanitizing hostnames should match Nova's utils.sanitize_hostname" <|
        List.map
            (\( hostname, expect ) ->
                test
                    (hostname ++ " should result in " ++ Maybe.withDefault "Nothing" expect)
                    (\_ -> Expect.equal (Helpers.sanitizeHostname hostname) expect)
            )
            testCases


automaticFloatingIpOptionSuite : Test
automaticFloatingIpOptionSuite =
    let
        network : { isShared : Bool, isExternal : Bool } -> OSTypes.Network
        network { isShared, isExternal } =
            { uuid = "deadbeef-dead-dead-dead-beefbeefbeef"
            , name = "some-network"
            , adminStateUp = True
            , status = "ACTIVE"
            , isExternal = isExternal
            , isShared = isShared
            }

        projectNetwork =
            network { isShared = False, isExternal = False }

        portOnProjectNetwork : String -> OSTypes.Port
        portOnProjectNetwork deviceOwner =
            { uuid = "cafebabe-cafe-cafe-cafe-babebabebabe"
            , deviceUuid = "some-device"
            , adminStateUp = True
            , status = "ACTIVE"
            , fixedIps = [ "89.47.49.97" ]
            , networkUuid = projectNetwork.uuid
            , deviceOwner = deviceOwner
            }
    in
    describe "Deciding whether the Automatic option assigns a floating IP"
        [ test "a private address gets a floating IP" <|
            \_ ->
                Helpers.automaticFloatingIpOption [] [ ( "192.168.1.10", Just projectNetwork ) ]
                    |> Expect.equal (UseFloatingIp CreateNewFloatingIp Attemptable)
        , test "a private address does not wait for its network" <|
            \_ ->
                Helpers.automaticFloatingIpOption [] [ ( "10.0.0.10", Nothing ) ]
                    |> Expect.equal (UseFloatingIp CreateNewFloatingIp Attemptable)
        , test "a private address on an external network gets none, as on a campus provider network" <|
            \_ ->
                Helpers.automaticFloatingIpOption [] [ ( "10.0.0.10", Just (network { isShared = True, isExternal = True }) ) ]
                    |> Expect.equal DoNotUseFloatingIp
        , test "a public address on a shared network gets none" <|
            \_ ->
                Helpers.automaticFloatingIpOption [] [ ( "149.165.150.10", Just (network { isShared = True, isExternal = False }) ) ]
                    |> Expect.equal DoNotUseFloatingIp
        , test "a public address on an external network gets none" <|
            \_ ->
                Helpers.automaticFloatingIpOption [] [ ( "149.165.150.10", Just (network { isShared = False, isExternal = True }) ) ]
                    |> Expect.equal DoNotUseFloatingIp
        , describe "a public address on the project's own network with a router interface gets a floating IP, as on Infomaniak"
            (List.map
                (\deviceOwner ->
                    test deviceOwner <|
                        \_ ->
                            Helpers.automaticFloatingIpOption [ portOnProjectNetwork deviceOwner ] [ ( "89.47.49.98", Just projectNetwork ) ]
                                |> Expect.equal (UseFloatingIp CreateNewFloatingIp Attemptable)
                )
                [ "network:router_interface", "network:router_interface_distributed", "network:ha_router_replicated_interface" ]
            )
        , test "a public address on a directly routed network with no router interface gets none" <|
            \_ ->
                Helpers.automaticFloatingIpOption [ portOnProjectNetwork "network:dhcp" ] [ ( "89.47.49.98", Just projectNetwork ) ]
                    |> Expect.equal DoNotUseFloatingIp
        , test "a router interface on another network does not count" <|
            \_ ->
                let
                    routerPort =
                        portOnProjectNetwork "network:router_interface"
                in
                Helpers.automaticFloatingIpOption [ { routerPort | networkUuid = "some-other-network" } ] [ ( "89.47.49.98", Just projectNetwork ) ]
                    |> Expect.equal DoNotUseFloatingIp
        , test "a public address on a network not loaded yet waits" <|
            \_ ->
                Helpers.automaticFloatingIpOption [] [ ( "89.47.49.98", Nothing ) ]
                    |> Expect.equal Automatic
        ]


floatingIpRefusalSuite : Test
floatingIpRefusalSuite =
    let
        details : String -> OSTypes.ServerDetails
        details floatingIpOption =
            { openstackStatus = OSTypes.ServerActive
            , created = Time.millisToPosix 0
            , powerState = OSTypes.PowerRunning
            , imageUuid = "image-uuid"
            , flavorId = "flavor-id"
            , keypairName = Nothing
            , metadata = [ { key = "exoFloatingIpOption", value = floatingIpOption } ]
            , userUuid = "user-uuid"
            , volumesAttached = []
            , tags = []
            , lockStatus = OSTypes.ServerUnlocked
            , fault = Nothing
            , taskState = Nothing
            , taskStateReported = True
            }

        noRouterForSubnet =
            { error = Http.BadStatus 404
            , body = """{"NeutronError": {"type": "ExternalGatewayForFloatingIPNotFound", "message": "External network ext-net-uuid is not reachable from subnet subnet-uuid.  Therefore, cannot associate Port port-uuid with a Floating IP.", "detail": ""}}"""
            }
    in
    describe "Settling Automatic on no floating IP when Neutron refuses one"
        [ test "a request is Automatic's when the server's metadata says the user chose Automatic" <|
            \_ ->
                Helpers.automaticFloatingIpChosen (details "automatic")
                    |> Expect.equal True
        , test "a request is not Automatic's when the user chose a floating IP at create" <|
            \_ ->
                Helpers.automaticFloatingIpChosen (details "useFloatingIp")
                    |> Expect.equal False
        , test "settles when the instance has a public address" <|
            \_ ->
                Helpers.floatingIpRefusalSettlesAutomatic True [ "89.47.49.98", "2001:db8::1" ] noRouterForSubnet
                    |> Expect.equal True
        , test "keeps the error when the instance has only private addresses" <|
            \_ ->
                Helpers.floatingIpRefusalSettlesAutomatic True [ "10.0.0.10", "2001:db8::1" ] noRouterForSubnet
                    |> Expect.equal False
        , test "keeps the error when the instance's only IPv4 addresses are shared, link-local or loopback ones" <|
            \_ ->
                [ "100.64.0.10", "100.127.255.1", "169.254.1.1", "127.0.0.1" ]
                    |> List.map (\ip -> Helpers.floatingIpRefusalSettlesAutomatic True [ ip ] noRouterForSubnet)
                    |> Expect.equal [ False, False, False, False ]
        , test "settles for a public address next to the shared address space" <|
            \_ ->
                [ "100.63.255.1", "100.128.0.1" ]
                    |> List.map (\ip -> Helpers.floatingIpRefusalSettlesAutomatic True [ ip ] noRouterForSubnet)
                    |> Expect.equal [ True, True ]
        , test "keeps the error when the user asked for the floating IP" <|
            \_ ->
                Helpers.floatingIpRefusalSettlesAutomatic False [ "89.47.49.98" ] noRouterForSubnet
                    |> Expect.equal False
        , test "keeps any other error" <|
            \_ ->
                Helpers.floatingIpRefusalSettlesAutomatic True [ "89.47.49.98" ] { error = Http.BadStatus 409, body = "" }
                    |> Expect.equal False
        ]


ipv4AddressInRfc1918SpaceSuite : Test
ipv4AddressInRfc1918SpaceSuite =
    describe "Telling private 172.16.0.0/12 addresses from public 172.x addresses"
        [ test "172.15.x is public" <|
            \_ ->
                Helpers.ipv4AddressInRfc1918Space "172.15.0.10"
                    |> Expect.equal (Ok PublicNonRfc1918Space)
        , test "172.16.x is private" <|
            \_ ->
                Helpers.ipv4AddressInRfc1918Space "172.16.0.10"
                    |> Expect.equal (Ok PrivateRfc1918Space)
        , test "172.31.x is private" <|
            \_ ->
                Helpers.ipv4AddressInRfc1918Space "172.31.255.10"
                    |> Expect.equal (Ok PrivateRfc1918Space)
        , test "172.32.x is public" <|
            \_ ->
                Helpers.ipv4AddressInRfc1918Space "172.32.0.10"
                    |> Expect.equal (Ok PublicNonRfc1918Space)
        ]


sharedExternalNetworkOptionsSuite : Test
sharedExternalNetworkOptionsSuite =
    let
        extNet : OSTypes.Network
        extNet =
            { uuid = "ext-net-uuid"
            , name = "Ext-Net"
            , adminStateUp = True
            , status = "ACTIVE"
            , isExternal = True
            , isShared = True
            }

        -- What Neutron answers when the cloud has no default external network to auto-allocate from
        noAutoAllocation =
            { error = Http.BadStatus 409, body = "" }
    in
    describe "Falling back to a shared external network when the project has no network of its own"
        [ test "one shared external network is selected automatically" <|
            \_ ->
                Helpers.sharedExternalNetworkOptions noAutoAllocation [ extNet ]
                    |> Expect.equal (AutoSelectedNetwork "ext-net-uuid")
        , describe "only when Neutron said auto-allocation isn't available"
            (List.map
                (\( description, error, expected ) ->
                    test description <|
                        \_ ->
                            Helpers.sharedExternalNetworkOptions { error = error, body = "" } [ extNet ]
                                |> Expect.equal expected
                )
                [ ( "a 400 falls back", Http.BadStatus 400, AutoSelectedNetwork "ext-net-uuid" )
                , ( "a 404 falls back", Http.BadStatus 404, AutoSelectedNetwork "ext-net-uuid" )
                , ( "a 409 falls back", Http.BadStatus 409, AutoSelectedNetwork "ext-net-uuid" )
                , ( "a 401 doesn't", Http.BadStatus 401, NoneAvailable )
                , ( "a 500 doesn't", Http.BadStatus 500, NoneAvailable )
                , ( "a 503 doesn't", Http.BadStatus 503, NoneAvailable )
                , ( "a network error doesn't", Http.NetworkError, NoneAvailable )
                , ( "a timeout doesn't", Http.Timeout, NoneAvailable )
                ]
            )
        , test "several shared external networks need a manual choice" <|
            \_ ->
                Helpers.sharedExternalNetworkOptions noAutoAllocation [ extNet, { extNet | uuid = "other-net-uuid", name = "Other-Net" } ]
                    |> Expect.equal ManualNetworkSelection
        , test "an external network that is not shared is not used" <|
            \_ ->
                Helpers.sharedExternalNetworkOptions noAutoAllocation [ { extNet | isShared = False } ]
                    |> Expect.equal NoneAvailable
        , test "a shared external network that is not active is not used" <|
            \_ ->
                Helpers.sharedExternalNetworkOptions noAutoAllocation [ { extNet | status = "DOWN" } ]
                    |> Expect.equal NoneAvailable
        , test "a shared external network that is administratively down is not used" <|
            \_ ->
                Helpers.sharedExternalNetworkOptions noAutoAllocation [ { extNet | adminStateUp = False } ]
                    |> Expect.equal NoneAvailable
        , test "no networks at all leaves none available" <|
            \_ ->
                Helpers.sharedExternalNetworkOptions noAutoAllocation []
                    |> Expect.equal NoneAvailable
        ]

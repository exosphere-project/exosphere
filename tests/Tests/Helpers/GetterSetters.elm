module Tests.Helpers.GetterSetters exposing (loginAlreadyImportedSuite, proxyDestinationIpSuite, securityGroupCreationOverQuotaSuite)

import Expect
import Helpers.GetterSetters
import Helpers.RemoteDataPlusPlus as RDPP
import Http
import OpenStack.Types as OSTypes
import Test exposing (Test, describe, test)
import Tests.Fixtures
import Time
import Types.SecurityGroupActions as SecurityGroupActions


loginAlreadyImportedSuite : Test
loginAlreadyImportedSuite =
    describe "deciding whether a scoped login is already held"
        [ describe "when the incoming region is settled"
            [ test "a project held in that region is the same project" <|
                \() ->
                    Helpers.GetterSetters.loginAlreadyImported (Just "IU") [ Just "IU" ]
                        |> Expect.equal True
            , test "the same project UUID held only in another region still needs importing" <|
                \() ->
                    Helpers.GetterSetters.loginAlreadyImported (Just "TACC") [ Just "IU" ]
                        |> Expect.equal False
            , test "one of several held regions matching is enough" <|
                \() ->
                    Helpers.GetterSetters.loginAlreadyImported (Just "TACC") [ Just "IU", Just "TACC" ]
                        |> Expect.equal True
            , test "none of several held regions matching still needs importing" <|
                \() ->
                    Helpers.GetterSetters.loginAlreadyImported (Just "JETSTREAM") [ Just "IU", Just "TACC" ]
                        |> Expect.equal False
            , test "holding nothing needs importing" <|
                \() ->
                    Helpers.GetterSetters.loginAlreadyImported (Just "IU") []
                        |> Expect.equal False
            , test "a project stored before regions were recorded counts as the same project" <|
                \() ->
                    Helpers.GetterSetters.loginAlreadyImported (Just "IU") [ Nothing ]
                        |> Expect.equal True
            ]
        , describe "when the incoming region is not settled"
            [ test "a project stored before regions were recorded counts, which is what refreshes rely on" <|
                \() ->
                    Helpers.GetterSetters.loginAlreadyImported Nothing [ Nothing ]
                        |> Expect.equal True
            , test "a project held in a named region still leaves another region to ask about" <|
                \() ->
                    Helpers.GetterSetters.loginAlreadyImported Nothing [ Just "IU" ]
                        |> Expect.equal False
            , test "several named regions still leave another region to ask about" <|
                \() ->
                    Helpers.GetterSetters.loginAlreadyImported Nothing [ Just "IU", Just "TACC" ]
                        |> Expect.equal False
            , test "one region-less project among named ones is enough" <|
                \() ->
                    Helpers.GetterSetters.loginAlreadyImported Nothing [ Just "IU", Nothing ]
                        |> Expect.equal True
            , test "holding nothing needs importing" <|
                \() ->
                    Helpers.GetterSetters.loginAlreadyImported Nothing []
                        |> Expect.equal False
            ]
        ]


proxyDestinationIpSuite : Test
proxyDestinationIpSuite =
    describe "picking the address the user app proxy reaches a server at"
        [ test "a floating IP is preferred over a global IPv6 address" <|
            \() ->
                Helpers.GetterSetters.proxyDestinationIp [ "149.165.153.239" ] [ "10.0.0.5", "2001:18e8:c02:110:0:1a::5" ]
                    |> Expect.equal (Just "149.165.153.239")
        , test "without a floating IP, the global IPv6 address is used" <|
            \() ->
                Helpers.GetterSetters.proxyDestinationIp [] [ "10.0.0.5", "fe80::f816:3eff:fe12:3456", "2001:18e8:c02:110:0:1a::5" ]
                    |> Expect.equal (Just "2001:18e8:c02:110:0:1a::5")
        , test "a server with only a link-local IPv6 address has nothing to reach" <|
            \() ->
                Helpers.GetterSetters.proxyDestinationIp [] [ "10.0.0.5", "fe80::f816:3eff:fe12:3456" ]
                    |> Expect.equal Nothing
        ]


securityGroupCreationOverQuotaSuite : Test
securityGroupCreationOverQuotaSuite =
    let
        group : String -> OSTypes.SecurityGroup
        group name =
            { uuid = name ++ "-uuid"
            , name = name
            , description = Nothing
            , rules = []
            , createdAt = Time.millisToPosix 0
            , tags = []
            }

        -- As `State.State` does when it receives a listing of the project's security groups.
        receiveListing names project =
            Helpers.GetterSetters.projectUpdateSecurityGroupCreationOverQuota
                { project | securityGroups = RDPP.RemoteDataPlusPlus (RDPP.DoHave (List.map group names) (Time.millisToPosix 0)) (RDPP.NotLoading Nothing) }
                "exosphere"
                (List.map group names)

        -- As `Rest.Neutron.ensureDefaultSecurityGroup` does on each listing that has no "exosphere" group.
        requestCreation project =
            Helpers.GetterSetters.projectUpsertSecurityGroupActions project
                (SecurityGroupActions.NewGroup "exosphere")
                (\actions -> { actions | pendingCreation = True })

        -- As `State.State` does when Neutron answers that request with an error.
        receiveError error body project =
            Helpers.GetterSetters.projectSetSecurityGroupCreationError project "exosphere" { error = error, body = body }

        receiveOverQuota =
            receiveError (Http.BadStatus 409) """{"NeutronError": {"type": "OverQuota", "message": "Quota exceeded for resources: ['security_group'].", "detail": ""}}"""

        -- The listing at hand may predate another client creating the group.
        firstCreation =
            Tests.Fixtures.project
                |> receiveListing [ "default" ]
                |> requestCreation

        overQuota =
            firstCreation
                |> receiveOverQuota

        confirmedOverQuota =
            overQuota
                |> receiveListing [ "default" ]

        isOverQuota project =
            Helpers.GetterSetters.securityGroupCreationOverQuota project "exosphere"

        creationOverQuota project =
            Helpers.GetterSetters.getSecurityGroupActions project (SecurityGroupActions.NewGroup "exosphere")
                |> Maybe.map .creationOverQuota
                |> Maybe.withDefault SecurityGroupActions.NotOverQuota
    in
    describe "falling back to the project's default security group"
        [ test "a quota refusal leaves it off until a new listing confirms the group is missing" <|
            \() ->
                isOverQuota overQuota
                    |> Expect.equal False
        , test "a quota refusal confirmed by a new listing without the group turns it on" <|
            \() ->
                isOverQuota confirmedOverQuota
                    |> Expect.equal True
        , test "a listing with the group after a quota refusal leaves it off and forgets the refusal" <|
            \() ->
                -- Another client created the group with the last of the quota.
                overQuota
                    |> receiveListing [ "default", "exosphere" ]
                    |> Expect.all
                        [ isOverQuota >> Expect.equal False
                        , creationOverQuota >> Expect.equal SecurityGroupActions.NotOverQuota
                        ]
        , test "a listing with the group forgets a confirmed refusal, so it stays off when the group is deleted later" <|
            \() ->
                confirmedOverQuota
                    |> receiveListing [ "default", "exosphere" ]
                    |> receiveListing [ "default" ]
                    |> isOverQuota
                    |> Expect.equal False
        , test "a timeout leaves it off, since the group may exist after all" <|
            \() ->
                firstCreation
                    |> receiveError Http.Timeout ""
                    |> receiveListing [ "default" ]
                    |> isOverQuota
                    |> Expect.equal False
        , test "a server error leaves it off" <|
            \() ->
                firstCreation
                    |> receiveError (Http.BadStatus 500) """{"NeutronError": {"type": "HTTPInternalServerError", "message": "Request Failed: internal server error while processing your request.", "detail": ""}}"""
                    |> receiveListing [ "default" ]
                    |> isOverQuota
                    |> Expect.equal False
        , test "a retry pending after a confirmed refusal keeps it on" <|
            \() ->
                confirmedOverQuota
                    |> requestCreation
                    |> isOverQuota
                    |> Expect.equal True
        , test "a retry refused for quota again keeps it on" <|
            \() ->
                confirmedOverQuota
                    |> requestCreation
                    |> receiveOverQuota
                    |> isOverQuota
                    |> Expect.equal True
        , test "a retry that times out turns it off" <|
            \() ->
                confirmedOverQuota
                    |> requestCreation
                    |> receiveError Http.Timeout ""
                    |> isOverQuota
                    |> Expect.equal False
        ]

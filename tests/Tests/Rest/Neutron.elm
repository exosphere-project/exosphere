module Tests.Rest.Neutron exposing (requestUpdateSecurityGroupRulesSuite)

import Expect
import Helpers.GetterSetters as GetterSetters
import OpenStack.SecurityGroupRule as Rule exposing (SecurityGroupRuleDirection(..), SecurityGroupRuleEthertype(..), defaultRules)
import Rest.Neutron
import Test exposing (Test, describe, test)
import Tests.Fixtures
import Time
import Types.SecurityGroupActions as SecurityGroupActions


requestUpdateSecurityGroupRulesSuite : Test
requestUpdateSecurityGroupRulesSuite =
    let
        -- The egress rules Neutron gives every new security group.
        neutronEgressIPv4 =
            { uuid = "3c0e45ff-adaf-4124-b083-bf390e5482ff"
            , ethertype = Ipv4
            , direction = Egress
            , protocol = Nothing
            , portRangeMin = Nothing
            , portRangeMax = Nothing
            , remoteIpPrefix = Nothing
            , remoteGroupUuid = Nothing
            , remoteAddressGroupUuid = Nothing
            , description = Just "Legacy default SG rule for egress traffic"
            }

        neutronEgressIPv6 =
            { neutronEgressIPv4 | uuid = "d5b0a6c2-27f4-4b5c-9ab2-1f6d3c1e9b10", ethertype = Ipv6, description = Just "" }

        newGroup =
            { uuid = "exosphere-uuid"
            , name = "exosphere"
            , description = Nothing
            , rules = [ neutronEgressIPv4, neutronEgressIPv6 ]
            , createdAt = Time.millisToPosix 0
            , tags = []
            }

        checkRequests source wanted existing ( started, creations, deletions ) =
            let
                group =
                    { newGroup | rules = [ existing ] }

                ( project, commands ) =
                    Rest.Neutron.requestCreatedSecurityGroupRules source Tests.Fixtures.project group [ Rule.securityGroupRuleToTemplate wanted ]
            in
            ( List.length commands
            , GetterSetters.getSecurityGroupActions project (SecurityGroupActions.ExtantGroup group.uuid) |> Maybe.map .pendingRuleChanges
            )
                |> Expect.equal ( started, Just { creations = creations, deletions = deletions, errors = [] } )

        templateIngressCount =
            defaultRules
                |> List.filter (\rule -> rule.direction == Ingress)
                |> List.length
    in
    describe "syncing a security group's rules with a template on its own"
        [ test "keeps Neutron's default egress rules and creates only the template's ingress rules" <|
            \_ ->
                let
                    ( newProject, cmds ) =
                        Rest.Neutron.requestUpdateSecurityGroupRules Tests.Fixtures.project newGroup defaultRules
                in
                Expect.all
                    [ \_ ->
                        GetterSetters.getSecurityGroupActions newProject (SecurityGroupActions.ExtantGroup newGroup.uuid)
                            |> Maybe.map .pendingRuleChanges
                            |> Expect.equal (Just { creations = templateIngressCount, deletions = 0, errors = [] })
                    , \_ ->
                        List.length cmds
                            |> Expect.equal templateIngressCount
                    ]
                    ()
        , test "automatic sync keeps Neutron's numeric GRE rule" <|
            \_ ->
                checkRequests SecurityGroupActions.AutomaticDefaultGroup
                    { neutronEgressIPv4 | protocol = Just Rule.ProtocolGre }
                    { neutronEgressIPv4 | protocol = Just (Rule.UnsupportedProtocol "47") }
                    ( 0, 0, 0 )
        , test "automatic sync keeps Neutron's unbounded TCP rule for a 1–65535 template" <|
            \_ ->
                let
                    tcp =
                        { neutronEgressIPv4 | protocol = Just Rule.ProtocolTcp }
                in
                checkRequests SecurityGroupActions.AutomaticDefaultGroup { tcp | portRangeMin = Just 1, portRangeMax = Just 65535 } tcp ( 0, 0, 0 )
        , test "a custom group reserves the replacement create but initially sends only the delete" <|
            \_ ->
                checkRequests SecurityGroupActions.UserCreatedGroup { neutronEgressIPv4 | description = Just "Outbound for the lab" } neutronEgressIPv4 ( 1, 1, 1 )
        , test "a custom group inherits a prepopulated description when the form leaves it blank" <|
            \_ ->
                checkRequests SecurityGroupActions.UserCreatedGroup { neutronEgressIPv4 | description = Nothing } neutronEgressIPv4 ( 0, 0, 0 )
        ]

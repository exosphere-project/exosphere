module Tests.Rest.Neutron exposing (requestUpdateSecurityGroupRulesSuite)

import Expect
import Helpers.GetterSetters as GetterSetters
import OpenStack.SecurityGroupRule exposing (SecurityGroupRuleDirection(..), SecurityGroupRuleEthertype(..), defaultRules)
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
        ]

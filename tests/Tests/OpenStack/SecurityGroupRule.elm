module Tests.OpenStack.SecurityGroupRule exposing (securityGroupRuleSuite)

import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import OpenStack.SecurityGroupRule as Rule exposing (SecurityGroupRuleDirection(..), SecurityGroupRuleEthertype(..), SecurityGroupRuleProtocol(..), buildRuleAllowAllOutgoingIPv4, compareSecurityGroupRuleLists, compareSecurityGroupRuleListsIgnoringDescription, defaultRules, isRuleShadowed, matchRule, matchRuleAndDescription, remoteSubsumedBy, securityGroupRuleDecoder, securityGroupRuleTemplateToRule, stringToSecurityGroupRuleProtocol)
import Test exposing (Test, describe, test)


securityGroupRuleSuite : Test
securityGroupRuleSuite =
    describe "Security Group Rule Tests"
        [ let
            prototype =
                { uuid = ""
                , ethertype = Ipv4
                , direction = Ingress
                , protocol = Just ProtocolTcp
                , portRangeMin = Just 22
                , portRangeMax = Just 22
                , remoteIpPrefix = Nothing
                , remoteGroupUuid = Nothing
                , remoteAddressGroupUuid = Nothing
                , description = Nothing
                }

            testCases =
                [ { description = "Blank descriptions do not impact rule matching"
                  , ruleA = { prototype | description = Just "" }
                  , ruleB = { prototype | description = Nothing }
                  , expected = True
                  }
                , { description = "The content of descriptions must match"
                  , ruleA = { prototype | description = Just "SSH" }
                  , ruleB = { prototype | description = Just "ssh" }
                  , expected = False
                  }
                , { description = "Description comparison ignores extra spaces"
                  , ruleA = { prototype | description = Just "SSH   " }
                  , ruleB = { prototype | description = Just "   SSH" }
                  , expected = True
                  }
                ]
          in
          describe "matchRuleAndDescription"
            (List.map
                (\{ description, ruleA, ruleB, expected } ->
                    test description <|
                        \_ ->
                            Expect.equal (matchRuleAndDescription ruleA ruleB) expected
                )
                testCases
            )
        , let
            prototype =
                { uuid = ""
                , ethertype = Ipv4
                , direction = Egress
                , protocol = Nothing
                , portRangeMin = Nothing
                , portRangeMax = Nothing
                , remoteIpPrefix = Nothing
                , remoteGroupUuid = Nothing
                , remoteAddressGroupUuid = Nothing
                , description = Nothing
                }

            ipv6 =
                { prototype | ethertype = Ipv6 }

            -- As decoded from Neutron's `protocol` field.
            protocol name =
                Just (stringToSecurityGroupRuleProtocol name)

            testCases =
                [ { description = "An IPv4 rule for 0.0.0.0/0 matches the same rule with no remote"
                  , ruleA = { prototype | remoteIpPrefix = Just "0.0.0.0/0" }
                  , ruleB = prototype
                  , expected = True
                  }
                , { description = "An IPv6 rule for ::/0 matches the same rule with no remote"
                  , ruleA = { ipv6 | remoteIpPrefix = Just "::/0" }
                  , ruleB = ipv6
                  , expected = True
                  }
                , { description = "Protocol 6 matches tcp"
                  , ruleA = { prototype | protocol = protocol "6" }
                  , ruleB = { prototype | protocol = protocol "tcp" }
                  , expected = True
                  }
                , { description = "Protocol 17 matches udp"
                  , ruleA = { prototype | protocol = protocol "17" }
                  , ruleB = { prototype | protocol = protocol "udp" }
                  , expected = True
                  }
                , { description = "Protocol 1 matches icmp"
                  , ruleA = { prototype | protocol = protocol "1" }
                  , ruleB = { prototype | protocol = protocol "icmp" }
                  , expected = True
                  }
                , { description = "Protocol 58 matches ipv6-icmp"
                  , ruleA = { ipv6 | protocol = protocol "58" }
                  , ruleB = { ipv6 | protocol = protocol "ipv6-icmp" }
                  , expected = True
                  }
                , { description = "Protocol 58 matches icmpv6"
                  , ruleA = { ipv6 | protocol = protocol "58" }
                  , ruleB = { ipv6 | protocol = protocol "icmpv6" }
                  , expected = True
                  }
                , { description = "On IPv6 rules, icmp matches ipv6-icmp"
                  , ruleA = { ipv6 | protocol = protocol "icmp" }
                  , ruleB = { ipv6 | protocol = protocol "ipv6-icmp" }
                  , expected = True
                  }
                , { description = "On IPv6 rules, protocol 1 matches ipv6-icmp"
                  , ruleA = { ipv6 | protocol = protocol "1" }
                  , ruleB = { ipv6 | protocol = protocol "ipv6-icmp" }
                  , expected = True
                  }
                , { description = "A full TCP port range is distinct from ports 1–65534"
                  , ruleA = { prototype | portRangeMin = Just 1, portRangeMax = Just 65535 }
                  , ruleB = { prototype | portRangeMin = Just 1, portRangeMax = Just 65534 }
                  , expected = False
                  }
                , { description = "Protocol zero is distinct from any protocol"
                  , ruleA = { prototype | protocol = protocol "0" }
                  , ruleB = { prototype | protocol = Nothing }
                  , expected = False
                  }
                , { description = "0.0.0.0/0 does not match 10.0.0.0/8"
                  , ruleA = { prototype | remoteIpPrefix = Just "0.0.0.0/0" }
                  , ruleB = { prototype | remoteIpPrefix = Just "10.0.0.0/8" }
                  , expected = False
                  }
                , { description = "tcp does not match udp"
                  , ruleA = { prototype | protocol = protocol "tcp" }
                  , ruleB = { prototype | protocol = protocol "udp" }
                  , expected = False
                  }
                , { description = "Protocol 6 does not match udp"
                  , ruleA = { prototype | protocol = protocol "6" }
                  , ruleB = { prototype | protocol = protocol "udp" }
                  , expected = False
                  }
                , { description = "The same prefix with a different ethertype does not match"
                  , ruleA = { prototype | remoteIpPrefix = Just "0.0.0.0/0" }
                  , ruleB = { ipv6 | remoteIpPrefix = Just "0.0.0.0/0" }
                  , expected = False
                  }
                , { description = "An unrestricted IPv4 rule does not match an unrestricted IPv6 rule"
                  , ruleA = { prototype | remoteIpPrefix = Just "0.0.0.0/0" }
                  , ruleB = { ipv6 | remoteIpPrefix = Just "::/0" }
                  , expected = False
                  }
                , { description = "On IPv4 rules, icmp does not match ipv6-icmp"
                  , ruleA = { prototype | protocol = protocol "icmp" }
                  , ruleB = { prototype | protocol = protocol "ipv6-icmp" }
                  , expected = False
                  }
                , { description = "0.0.0.0/0 does not match a remote group"
                  , ruleA = { prototype | remoteIpPrefix = Just "0.0.0.0/0" }
                  , ruleB = { prototype | remoteGroupUuid = Just "0b8e6f1c-5d2a-4f3e-9c7b-2a1d4e6f8a90" }
                  , expected = False
                  }
                ]
          in
          describe "matchRule"
            (List.map
                (\{ description, ruleA, ruleB, expected } ->
                    test description <|
                        \_ ->
                            Expect.equal (matchRule ruleA ruleB) expected
                )
                testCases
            )
        , let
            prototype =
                buildRuleAllowAllOutgoingIPv4 |> securityGroupRuleTemplateToRule

            testCases =
                [ { description = "Matching remotes subsume each other"
                  , ruleA = prototype
                  , ruleB = prototype
                  , expected = True
                  }
                , { description = "A more specific remote is subsumed by a broader one"
                  , ruleA = { prototype | remoteIpPrefix = Just "192.168.1.0/24" }
                  , ruleB = prototype
                  , expected = True
                  }
                , { description = "A broader remote is not subsumed by a more specific one"
                  , ruleA = prototype
                  , ruleB = { prototype | remoteIpPrefix = Just "192.168.1.0/24" }
                  , expected = False
                  }
                ]
          in
          describe "remoteSubsumedBy"
            (List.map
                (\{ description, ruleA, ruleB, expected } ->
                    test description <|
                        \_ ->
                            Expect.equal (remoteSubsumedBy ruleA ruleB) expected
                )
                testCases
            )
        , let
            prototype =
                buildRuleAllowAllOutgoingIPv4 |> securityGroupRuleTemplateToRule

            testCases =
                [ { description = "A rule cannot shadow itself"
                  , rule = prototype
                  , rules = [ prototype ]
                  , expected = False
                  }
                , { description = "A more specific remote rule is shadowed by a broader one"
                  , rule = { prototype | remoteIpPrefix = Just "192.168.1.0/24", uuid = "689e7ceb-d402-4cca-849c-4d3b921d4a9d" }
                  , rules = [ prototype ]
                  , expected = True
                  }
                , { description = "A broader remote rule is not shadowed by a more specific one"
                  , rule = prototype
                  , rules = [ { prototype | remoteIpPrefix = Just "192.168.1.0/24", uuid = "689e7ceb-d402-4cca-849c-4d3b921d4a9d" } ]
                  , expected = False
                  }
                ]
          in
          describe "isRuleShadowed"
            (List.map
                (\{ description, rule, rules, expected } ->
                    test description <|
                        \_ ->
                            Expect.equal (isRuleShadowed rule rules) expected
                )
                testCases
            )
        , let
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

            template =
                defaultRules |> List.map securityGroupRuleTemplateToRule

            templateIngress =
                template |> List.filter (\rule -> rule.direction == Ingress)

            httpIngress =
                { neutronEgressIPv4 | direction = Ingress, protocol = Just ProtocolTcp, portRangeMin = Just 80, portRangeMax = Just 80, description = Nothing }
          in
          describe "comparing rule lists"
            [ test "Neutron's default egress rules count as the template's egress rules when descriptions are ignored" <|
                \_ ->
                    compareSecurityGroupRuleListsIgnoringDescription [ neutronEgressIPv4, neutronEgressIPv6 ] template
                        |> Expect.equal { extra = [], missing = templateIngress }
            , test "Egress rules with an explicit unrestricted prefix count as the template's egress rules when descriptions are ignored" <|
                \_ ->
                    compareSecurityGroupRuleListsIgnoringDescription
                        [ { neutronEgressIPv4 | remoteIpPrefix = Just "0.0.0.0/0" }
                        , { neutronEgressIPv6 | remoteIpPrefix = Just "::/0" }
                        ]
                        template
                        |> Expect.equal { extra = [], missing = templateIngress }
            , test "A rule with a different impact is still extra when descriptions are ignored" <|
                \_ ->
                    compareSecurityGroupRuleListsIgnoringDescription (httpIngress :: template) template
                        |> Expect.equal { extra = [ httpIngress ], missing = [] }
            , test "An egress rule restricted to a remote address group doesn't count as the template's unrestricted egress rule" <|
                \_ ->
                    let
                        restrictedEgressIPv4 =
                            { neutronEgressIPv4 | remoteAddressGroupUuid = Just "6f2d9c1e-8b4a-4e7f-a3c5-0d1b2e3f4a5b" }
                    in
                    compareSecurityGroupRuleListsIgnoringDescription [ restrictedEgressIPv4, neutronEgressIPv6 ] template
                        |> Expect.equal
                            { extra = [ restrictedEgressIPv4 ]
                            , missing = template |> List.filter (\rule -> not (rule.direction == Egress && rule.ethertype == Ipv6))
                            }
            , test "only the matching rule is replaced and its posted description survives a read-back" <|
                \_ ->
                    let
                        description =
                            "Outbound for the lab"

                        wanted =
                            { neutronEgressIPv4 | uuid = "", description = Just description }

                        changes =
                            Rule.compareNewSecurityGroupRules [ neutronEgressIPv4, neutronEgressIPv6 ] [ wanted, httpIngress ]
                                |> Rule.sequenceRuleChanges
                    in
                    case changes.delete of
                        [ ( original, Just replacement ), ( obsolete, Nothing ) ] ->
                            let
                                -- Add Neutron's assigned ID to the posted rule and decode it as a GET response.
                                readBack =
                                    Rule.encode "group" replacement
                                        |> Decode.decodeValue (Decode.field "security_group_rule" (Decode.keyValuePairs Decode.value))
                                        |> Result.andThen
                                            (\fields ->
                                                Encode.object (( "id", Encode.string "new-rule" ) :: fields)
                                                    |> Decode.decodeValue securityGroupRuleDecoder
                                            )
                            in
                            Expect.all
                                [ \_ -> Expect.equal ( neutronEgressIPv4.uuid, neutronEgressIPv6.uuid, [ httpIngress ] ) ( original, obsolete, changes.create )
                                , \_ -> Expect.equal (Ok (Just description)) (Result.map .description readBack)
                                , \_ -> Expect.equal (Ok { extra = [], missing = [] }) (Result.map (\rule -> Rule.compareNewSecurityGroupRules [ rule ] [ wanted ]) readBack)
                                ]
                                ()

                        _ ->
                            Expect.fail "Expected one deferred replacement and one deletion"
            , test "Neutron's default egress rules are both extra and missing when descriptions count" <|
                \_ ->
                    compareSecurityGroupRuleLists [ neutronEgressIPv4, neutronEgressIPv6 ] template
                        |> Expect.equal
                            { extra = [ neutronEgressIPv4, neutronEgressIPv6 ]
                            , missing = template
                            }
            ]
        , let
            ruleJson remoteAddressGroupField =
                """{"id": "3c0e45ff-adaf-4124-b083-bf390e5482ff", "ethertype": "IPv4", "direction": "egress", "protocol": null, "port_range_min": null, "port_range_max": null, "remote_ip_prefix": null, "remote_group_id": null, """
                    ++ remoteAddressGroupField
                    ++ """"description": ""}"""

            decodeRemoteAddressGroup remoteAddressGroupField =
                Decode.decodeString securityGroupRuleDecoder (ruleJson remoteAddressGroupField)
                    |> Result.map .remoteAddressGroupUuid
          in
          describe "securityGroupRuleDecoder"
            [ test "reads a rule's remote address group" <|
                \_ ->
                    decodeRemoteAddressGroup """"remote_address_group_id": "6f2d9c1e-8b4a-4e7f-a3c5-0d1b2e3f4a5b", """
                        |> Expect.equal (Ok (Just "6f2d9c1e-8b4a-4e7f-a3c5-0d1b2e3f4a5b"))
            , test "reads a null remote address group as none" <|
                \_ ->
                    decodeRemoteAddressGroup """"remote_address_group_id": null, """
                        |> Expect.equal (Ok Nothing)
            , test "reads a rule from older Neutron, which has no remote address group field" <|
                \_ ->
                    decodeRemoteAddressGroup ""
                        |> Expect.equal (Ok Nothing)
            ]
        ]

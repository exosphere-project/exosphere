module Tests.Page.SecurityGroupForm exposing (withCreatedSecurityGroupSuite)

import Expect
import OpenStack.SecurityGroupRule exposing (SecurityGroupRule, SecurityGroupRuleDirection(..), SecurityGroupRuleEthertype(..))
import Page.SecurityGroupForm as SecurityGroupForm
import Page.SecurityGroupRuleForm as SecurityGroupRuleForm
import Rest.Neutron
import Test exposing (Test, describe, test)
import Tests.Fixtures
import Time


withCreatedSecurityGroupSuite : Test
withCreatedSecurityGroupSuite =
    let
        formRule : SecurityGroupRule
        formRule =
            { uuid = "0"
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

        -- Neutron 2023.2 and later describe the egress rules they give a new group.
        neutronRule =
            { formRule | uuid = "3c0e45ff-adaf-4124-b083-bf390e5482ff", description = Just "Legacy default SG rule for egress traffic" }

        createdGroup =
            { uuid = "group-uuid"
            , name = "lab"
            , description = Nothing
            , rules = [ neutronRule ]
            , createdAt = Time.millisToPosix 0
            , tags = []
            }

        afterCreating rule =
            let
                form =
                    SecurityGroupForm.init { name = "lab" }
            in
            SecurityGroupForm.withCreatedSecurityGroup createdGroup { form | rules = [ rule ] }

        requestsOnUpdate form =
            Rest.Neutron.requestUpdateSecurityGroupRulesAndDescriptions Tests.Fixtures.project createdGroup (SecurityGroupForm.securityGroupUpdateFromForm form).rules
                |> Tuple.second
                |> List.length
    in
    describe "Page.SecurityGroupForm.withCreatedSecurityGroup"
        [ test "updating after creating leaves Neutron's egress rule alone when its description was left blank" <|
            \_ ->
                afterCreating formRule
                    |> requestsOnUpdate
                    |> Expect.equal 0
        , test "a rule editor left open while creating takes the cloud's description too" <|
            \_ ->
                let
                    form =
                        SecurityGroupForm.init { name = "lab" }
                in
                SecurityGroupForm.withCreatedSecurityGroup createdGroup { form | rules = [ formRule ], securityGroupRuleForm = Just (SecurityGroupRuleForm.init formRule) }
                    |> .securityGroupRuleForm
                    |> Maybe.map (.rule >> .description)
                    |> Expect.equal (Just neutronRule.description)
        , test "a description cleared after creating is still an edit" <|
            \_ ->
                let
                    form =
                        afterCreating formRule
                in
                { form | rules = List.map (\rule -> { rule | description = Just "" }) form.rules }
                    |> requestsOnUpdate
                    |> Expect.equal 1
        , test "a description typed in the form is kept" <|
            \_ ->
                (afterCreating { formRule | description = Just "Outbound for the lab" }).rules
                    |> List.map .description
                    |> Expect.equal [ Just "Outbound for the lab" ]
        ]

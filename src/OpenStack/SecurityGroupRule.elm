module OpenStack.SecurityGroupRule exposing
    ( Remote(..)
    , SecurityGroupRule
    , SecurityGroupRuleDirection(..)
    , SecurityGroupRuleEthertype(..)
    , SecurityGroupRuleProtocol(..)
    , SecurityGroupRuleTemplate
    , SecurityGroupRuleUuid
    , SecurityGroupUuid
    , buildRuleAllowAllOutgoingIPv4
    , buildRuleGuacamole
    , buildRuleIcmp
    , buildRuleMosh
    , buildRuleSsh
    , buildRuleSshIPv6
    , buildRuleTcpEgress
    , buildRuleTcpIngress
    , canonicalProtocol
    , compareNewSecurityGroupRules
    , compareSecurityGroupRuleLists
    , compareSecurityGroupRuleListsIgnoringDescription
    , decodeDirection
    , defaultRules
    , directionToString
    , encode
    , etherTypeToString
    , fillBlankDescription
    , getRemote
    , isRuleShadowed
    , matchRule
    , matchRuleAndDescription
    , portRangeSubsumedBy
    , portRangeToString
    , protocolSubsumedBy
    , protocolToString
    , remoteMatch
    , remoteSubsumedBy
    , securityGroupRuleDecoder
    , securityGroupRuleTemplateToRule
    , securityGroupRuleToTemplate
    , sequenceRuleChanges
    , stringToSecurityGroupRuleDirection
    , stringToSecurityGroupRuleEthertype
    , stringToSecurityGroupRuleProtocol
    )

import Dict
import Helpers.String exposing (removeEmptiness)
import Json.Decode as Decode
import Json.Decode.Pipeline as Pipeline
import Json.Encode as Encode
import List.Extra
import OpenStack.HelperTypes as HelperTypes
import String


type alias SecurityGroupRule =
    { uuid : SecurityGroupRuleUuid
    , ethertype : SecurityGroupRuleEthertype
    , direction : SecurityGroupRuleDirection
    , protocol : Maybe SecurityGroupRuleProtocol
    , portRangeMin : Maybe Int
    , portRangeMax : Maybe Int
    , remoteIpPrefix : Maybe String
    , remoteGroupUuid : Maybe SecurityGroupRuleUuid
    , remoteAddressGroupUuid : Maybe String
    , description : Maybe String
    }


type alias SecurityGroupRuleTemplate =
    { ethertype : SecurityGroupRuleEthertype
    , direction : SecurityGroupRuleDirection
    , protocol : Maybe SecurityGroupRuleProtocol
    , portRangeMin : Maybe Int
    , portRangeMax : Maybe Int
    , remoteIpPrefix : Maybe String
    , remoteGroupUuid : Maybe SecurityGroupRuleUuid
    , description : Maybe String
    }


securityGroupRuleTemplateToRule : SecurityGroupRuleTemplate -> SecurityGroupRule
securityGroupRuleTemplateToRule { ethertype, direction, protocol, portRangeMin, portRangeMax, remoteIpPrefix, remoteGroupUuid, description } =
    { uuid = ""
    , ethertype = ethertype
    , direction = direction
    , protocol = protocol
    , portRangeMin = portRangeMin
    , portRangeMax = portRangeMax
    , remoteIpPrefix = remoteIpPrefix
    , remoteGroupUuid = remoteGroupUuid
    , remoteAddressGroupUuid = Nothing
    , description = removeEmptiness description
    }


securityGroupRuleToTemplate : SecurityGroupRule -> SecurityGroupRuleTemplate
securityGroupRuleToTemplate { ethertype, direction, protocol, portRangeMin, portRangeMax, remoteIpPrefix, remoteGroupUuid, description } =
    { ethertype = ethertype
    , direction = direction
    , protocol = protocol
    , portRangeMin = portRangeMin
    , portRangeMax = portRangeMax
    , remoteIpPrefix = remoteIpPrefix
    , remoteGroupUuid = remoteGroupUuid
    , description = removeEmptiness description
    }


{-| Compare security group rules. If they have the same impact, they are equal.
-}
matchRule : SecurityGroupRule -> SecurityGroupRule -> Bool
matchRule ruleA ruleB =
    effectKey ruleA == effectKey ruleB


{-| A rule's impact in one canonical form. Like Neutron's own duplicate check, it reads a protocol number as the protocol's name, and the unrestricted prefix of the rule's ethertype (`0.0.0.0/0` or `::/0`) as no remote.
-}
effectKey :
    SecurityGroupRule
    ->
        { ethertype : SecurityGroupRuleEthertype
        , direction : SecurityGroupRuleDirection
        , protocol : SecurityGroupRuleProtocol
        , ports : ( Maybe Int, Maybe Int )
        , remote : Maybe Remote
        }
effectKey rule =
    { ethertype = rule.ethertype
    , direction = rule.direction
    , protocol = canonicalProtocol rule.ethertype (Maybe.withDefault AnyProtocol rule.protocol)
    , ports =
        case ( rule.portRangeMin, rule.portRangeMax ) of
            ( Just 1, Just 65535 ) ->
                ( Nothing, Nothing )

            bounds ->
                bounds
    , remote =
        case ( rule.ethertype, getRemote rule ) of
            ( Ipv4, Just (RemoteIpPrefix "0.0.0.0/0") ) ->
                Nothing

            ( Ipv6, Just (RemoteIpPrefix "::/0") ) ->
                Nothing

            ( _, remote ) ->
                remote
    }


{-| A protocol as Neutron reads it on a rule with the given ethertype: a protocol number as the protocol's name, and ICMP on an IPv6 rule as ICMPv6.
-}
canonicalProtocol : SecurityGroupRuleEthertype -> SecurityGroupRuleProtocol -> SecurityGroupRuleProtocol
canonicalProtocol ethertype protocol =
    let
        named =
            case protocol of
                UnsupportedProtocol value ->
                    Dict.get (String.toLower value) neutronProtocols
                        |> Maybe.withDefault protocol

                _ ->
                    protocol
    in
    if ethertype == Ipv6 && named == ProtocolIcmp then
        ProtocolIcmpv6

    else
        named



-- Neutron's IP_PROTOCOL_MAP. Protocol zero has both names; neither means "any".


neutronProtocols : Dict.Dict String SecurityGroupRuleProtocol
neutronProtocols =
    Dict.fromList
        [ ( "0", UnsupportedProtocol "ip" )
        , ( "1", ProtocolIcmp )
        , ( "2", ProtocolIgmp )
        , ( "4", UnsupportedProtocol "ipip" )
        , ( "6", ProtocolTcp )
        , ( "8", ProtocolEgp )
        , ( "17", ProtocolUdp )
        , ( "33", ProtocolDccp )
        , ( "41", ProtocolIpv6Encap )
        , ( "43", ProtocolIpv6Route )
        , ( "44", ProtocolIpv6Frag )
        , ( "46", ProtocolRsvp )
        , ( "47", ProtocolGre )
        , ( "50", ProtocolEsp )
        , ( "51", ProtocolAh )
        , ( "58", ProtocolIcmpv6 )
        , ( "59", ProtocolIpv6Nonxt )
        , ( "60", ProtocolIpv6Opts )
        , ( "89", ProtocolOspf )
        , ( "112", ProtocolVrrp )
        , ( "113", ProtocolPgm )
        , ( "132", ProtocolSctp )
        , ( "136", ProtocolUdpLite )
        , ( "ip", UnsupportedProtocol "ip" )
        , ( "hopopt", UnsupportedProtocol "ip" )
        , ( "ipip", UnsupportedProtocol "ipip" )
        ]


{-| Compare security group rules based on rule impact & description.
-}
matchRuleAndDescription : SecurityGroupRule -> SecurityGroupRule -> Bool
matchRuleAndDescription ruleA ruleB =
    matchRule ruleA ruleB
        && ((ruleA.description == ruleB.description)
                -- Treat `Just ""` & `Nothing` as equivalent.
                --  (Neutron tends to return `"description": ""` when it's not specified on creation.)
                || (removeEmptiness ruleA.description == removeEmptiness ruleB.description)
           )


{-| Is the scope of this rule already covered by any of the given rules?
-}
isRuleShadowed : SecurityGroupRule -> List SecurityGroupRule -> Bool
isRuleShadowed rule rules =
    List.any (\r -> isSubsumedBy rule r) rules


{-| Is the scope of rule A distinctly covered by rule B?

e.g. Rule A allows TCP ingress on port 80; rule B allows TCP ingress on all ports.

-}
isSubsumedBy : SecurityGroupRule -> SecurityGroupRule -> Bool
isSubsumedBy ruleA ruleB =
    ruleA.uuid
        /= ruleB.uuid
        && (not <| matchRule ruleA ruleB)
        && (ruleA.direction == ruleB.direction)
        && (ruleA.ethertype == ruleB.ethertype)
        && protocolSubsumedBy ruleA.protocol ruleB.protocol
        && portRangeSubsumedBy ( ruleA.portRangeMin, ruleA.portRangeMax ) ( ruleB.portRangeMin, ruleB.portRangeMax )
        && remoteSubsumedBy ruleA ruleB


protocolSubsumedBy : Maybe SecurityGroupRuleProtocol -> Maybe SecurityGroupRuleProtocol -> Bool
protocolSubsumedBy protocolA protocolB =
    case ( protocolA, protocolB ) of
        ( Nothing, Nothing ) ->
            True

        ( Just _, Nothing ) ->
            -- RuleB applies to any protocol.
            True

        ( Just pA, Just pB ) ->
            pA == pB

        ( Nothing, Just _ ) ->
            -- RuleA applies to any protocol, but RuleB is more specific.
            False


portRangeSubsumedBy : ( Maybe Int, Maybe Int ) -> ( Maybe Int, Maybe Int ) -> Bool
portRangeSubsumedBy ( portMinA, portMaxA ) ( portMinB, portMaxB ) =
    let
        minA =
            Maybe.withDefault 0 portMinA

        maxA =
            Maybe.withDefault 65535 portMaxA

        minB =
            Maybe.withDefault 0 portMinB

        maxB =
            Maybe.withDefault 65535 portMaxB
    in
    (minB <= minA) && (maxA <= maxB)


{-| A remote is either an IP prefix or a security group uuid.
-}
type Remote
    = RemoteIpPrefix String
    | RemoteGroupUuid String


getRemote : SecurityGroupRule -> Maybe Remote
getRemote rule =
    case ( rule.remoteIpPrefix, rule.remoteGroupUuid ) of
        ( Just ipPrefix, Nothing ) ->
            Just (RemoteIpPrefix ipPrefix)

        ( Nothing, Just groupUuid ) ->
            Just (RemoteGroupUuid groupUuid)

        ( Nothing, Nothing ) ->
            Nothing

        ( Just _, Just _ ) ->
            -- Should not happen since IP & remote group are mutually exclusive.
            Nothing


remoteMatch : Remote -> Remote -> Bool
remoteMatch remoteA remoteB =
    case ( remoteA, remoteB ) of
        ( RemoteIpPrefix ipA, RemoteIpPrefix ipB ) ->
            ipA == ipB

        ( RemoteGroupUuid groupA, RemoteGroupUuid groupB ) ->
            groupA == groupB

        ( _, _ ) ->
            False


remoteSubsumedBy : SecurityGroupRule -> SecurityGroupRule -> Bool
remoteSubsumedBy ruleA ruleB =
    let
        remoteA =
            getRemote ruleA

        remoteB =
            getRemote ruleB
    in
    case ( remoteA, remoteB ) of
        ( Nothing, Nothing ) ->
            True

        ( Just _, Nothing ) ->
            -- RuleB applies to any remote, subsumes RuleA.
            True

        ( Just ra, Just rb ) ->
            -- TODO: Parse CIDR notation and compare ranges instead of using strict match for IP prefix.
            remoteMatch ra rb

        ( Nothing, Just _ ) ->
            -- RuleA applies to any remote, RuleB is more specific.
            False


buildRuleTcpIngress : SecurityGroupRuleEthertype -> Int -> String -> SecurityGroupRuleTemplate
buildRuleTcpIngress ethertype portNumber description =
    { ethertype = ethertype
    , direction = Ingress
    , protocol = Just ProtocolTcp
    , portRangeMin = Just portNumber
    , portRangeMax = Just portNumber
    , remoteIpPrefix = Nothing
    , remoteGroupUuid = Nothing
    , description = Just description
    }


buildRuleTcpEgress : Int -> String -> SecurityGroupRuleTemplate
buildRuleTcpEgress portNumber description =
    { ethertype = Ipv4
    , direction = Egress
    , protocol = Just ProtocolTcp
    , portRangeMin = Just portNumber
    , portRangeMax = Just portNumber
    , remoteIpPrefix = Nothing
    , remoteGroupUuid = Nothing
    , description = Just description
    }


buildRuleIcmp : SecurityGroupRuleTemplate
buildRuleIcmp =
    { ethertype = Ipv4
    , direction = Ingress
    , protocol = Just ProtocolIcmp
    , portRangeMin = Nothing
    , portRangeMax = Nothing
    , remoteIpPrefix = Nothing
    , remoteGroupUuid = Nothing
    , description = Just "Ping"
    }


buildRuleIcmpIPv6 : SecurityGroupRuleTemplate
buildRuleIcmpIPv6 =
    { ethertype = Ipv6
    , direction = Ingress
    , protocol = Just ProtocolIcmpv6
    , portRangeMin = Nothing
    , portRangeMax = Nothing
    , remoteIpPrefix = Nothing
    , remoteGroupUuid = Nothing
    , description = Just "Ping IPv6"
    }


buildRuleMosh : SecurityGroupRuleTemplate
buildRuleMosh =
    -- TODO: Remove Mosh from the default rules.
    { ethertype = Ipv4
    , direction = Ingress
    , protocol = Just ProtocolUdp
    , portRangeMin = Just 60000
    , portRangeMax = Just 61000
    , remoteIpPrefix = Nothing
    , remoteGroupUuid = Nothing
    , description = Just "Mosh"
    }


buildRuleExposeAllIncomingPorts : SecurityGroupRuleTemplate
buildRuleExposeAllIncomingPorts =
    { ethertype = Ipv4
    , direction = Ingress
    , protocol = Just ProtocolTcp
    , portRangeMin = Nothing
    , portRangeMax = Nothing
    , remoteIpPrefix = Nothing
    , remoteGroupUuid = Nothing
    , description = Just "Expose all incoming ports"
    }


buildRuleExposeAllIncomingPortsIPv6 : SecurityGroupRuleTemplate
buildRuleExposeAllIncomingPortsIPv6 =
    { ethertype = Ipv6
    , direction = Ingress
    , protocol = Just ProtocolTcp
    , portRangeMin = Nothing
    , portRangeMax = Nothing
    , remoteIpPrefix = Nothing
    , remoteGroupUuid = Nothing
    , description = Just "Expose all incoming ports IPv6"
    }


buildRuleAllowAllOutgoingIPv4 : SecurityGroupRuleTemplate
buildRuleAllowAllOutgoingIPv4 =
    { ethertype = Ipv4
    , direction = Egress
    , protocol = Nothing
    , portRangeMin = Nothing
    , portRangeMax = Nothing
    , remoteIpPrefix = Nothing
    , remoteGroupUuid = Nothing
    , description = Just "Allow all outgoing IPv4 traffic"
    }


buildRuleAllowAllOutgoingIPv6 : SecurityGroupRuleTemplate
buildRuleAllowAllOutgoingIPv6 =
    { ethertype = Ipv6
    , direction = Egress
    , protocol = Nothing
    , portRangeMin = Nothing
    , portRangeMax = Nothing
    , remoteIpPrefix = Nothing
    , remoteGroupUuid = Nothing
    , description = Just "Allow all outgoing IPv6 traffic"
    }


buildRuleSsh : SecurityGroupRuleTemplate
buildRuleSsh =
    buildRuleTcpIngress Ipv4 22 "SSH"


buildRuleSshIPv6 : SecurityGroupRuleTemplate
buildRuleSshIPv6 =
    buildRuleTcpIngress Ipv6 22 "SSH IPv6"


buildRuleGuacamole : SecurityGroupRuleTemplate
buildRuleGuacamole =
    buildRuleTcpIngress Ipv4 49528 "Guacamole"


buildRuleGuacamoleIPv6 : SecurityGroupRuleTemplate
buildRuleGuacamoleIPv6 =
    buildRuleTcpIngress Ipv6 49528 "Guacamole IPv6"


buildRuleWorkflowIPv6 : SecurityGroupRuleTemplate
buildRuleWorkflowIPv6 =
    buildRuleTcpIngress Ipv6 8888 "Workflow IPv6"


defaultRules : List SecurityGroupRuleTemplate
defaultRules =
    [ buildRuleSsh
    , buildRuleSshIPv6
    , buildRuleGuacamoleIPv6
    , buildRuleWorkflowIPv6
    , buildRuleIcmp
    , buildRuleIcmpIPv6
    , buildRuleMosh
    , buildRuleExposeAllIncomingPorts
    , buildRuleExposeAllIncomingPortsIPv6
    , buildRuleAllowAllOutgoingIPv4
    , buildRuleAllowAllOutgoingIPv6
    ]


{-| The form cannot represent remote address groups, but Neutron distinguishes them
when deciding whether two rules are duplicates.
-}
sameNeutronRule : SecurityGroupRule -> SecurityGroupRule -> Bool
sameNeutronRule existing wanted =
    matchRule existing wanted && existing.remoteAddressGroupUuid == wanted.remoteAddressGroupUuid


compareSecurityGroupRuleLists : List SecurityGroupRule -> List SecurityGroupRule -> { extra : List SecurityGroupRule, missing : List SecurityGroupRule }
compareSecurityGroupRuleLists =
    compareRuleListsBy matchRuleAndDescription


compareSecurityGroupRuleListsIgnoringDescription : List SecurityGroupRule -> List SecurityGroupRule -> { extra : List SecurityGroupRule, missing : List SecurityGroupRule }
compareSecurityGroupRuleListsIgnoringDescription =
    compareRuleListsBy sameNeutronRule


{-| When creating a custom group, keep the cloud's default description unless
the form explicitly supplied one.
-}
compareNewSecurityGroupRules : List SecurityGroupRule -> List SecurityGroupRule -> { extra : List SecurityGroupRule, missing : List SecurityGroupRule }
compareNewSecurityGroupRules =
    compareRuleListsBy
        (\existing wanted ->
            sameNeutronRule existing wanted
                && (wanted.description == Nothing || wanted.description == existing.description)
        )


{-| Give a rule without a description the one its equivalent existing rule has.
-}
fillBlankDescription : List SecurityGroupRule -> SecurityGroupRule -> SecurityGroupRule
fillBlankDescription existing rule =
    if removeEmptiness rule.description == Nothing then
        { rule
            | description =
                List.Extra.find (\old -> sameNeutronRule old rule) existing
                    |> Maybe.andThen .description
        }

    else
        rule


compareRuleListsBy :
    (SecurityGroupRule -> SecurityGroupRule -> Bool)
    -> List SecurityGroupRule
    -> List SecurityGroupRule
    -> { extra : List SecurityGroupRule, missing : List SecurityGroupRule }
compareRuleListsBy matches existing wanted =
    { extra = List.filter (\rule -> not (List.any (matches rule) wanted)) existing
    , missing = List.filter (\rule -> not (List.any (\old -> matches old rule) existing)) wanted
    }


{-| Neutron has no in-place rule update. Only create an equivalent replacement
after its original has been deleted, otherwise Neutron can reject the create
as a duplicate while the delete succeeds.
-}
sequenceRuleChanges :
    { extra : List SecurityGroupRule, missing : List SecurityGroupRule }
    -> { create : List SecurityGroupRule, delete : List ( SecurityGroupRuleUuid, Maybe SecurityGroupRule ) }
sequenceRuleChanges { extra, missing } =
    let
        pairDeletion old changes =
            case List.Extra.find (sameNeutronRule old) changes.create of
                Just replacement ->
                    { create = List.Extra.remove replacement changes.create
                    , delete = ( old.uuid, Just replacement ) :: changes.delete
                    }

                Nothing ->
                    { changes | delete = ( old.uuid, Nothing ) :: changes.delete }
    in
    List.foldr pairDeletion { create = missing, delete = [] } extra


type alias SecurityGroupRuleUuid =
    String


type alias SecurityGroupUuid =
    HelperTypes.Uuid


type SecurityGroupRuleDirection
    = Ingress
    | Egress
    | UnsupportedDirection String


type SecurityGroupRuleEthertype
    = Ipv4
    | Ipv6
    | UnsupportedEthertype String


type SecurityGroupRuleProtocol
    = AnyProtocol
    | ProtocolIcmp
    | ProtocolIcmpv6
    | ProtocolTcp
    | ProtocolUdp
    | ProtocolAh
    | ProtocolDccp
    | ProtocolEgp
    | ProtocolEsp
    | ProtocolGre
    | ProtocolIgmp
    | ProtocolIpv6Encap
    | ProtocolIpv6Frag
    | ProtocolIpv6Nonxt
    | ProtocolIpv6Opts
    | ProtocolIpv6Route
    | ProtocolOspf
    | ProtocolPgm
    | ProtocolRsvp
    | ProtocolSctp
    | ProtocolUdpLite
    | ProtocolVrrp
    | UnsupportedProtocol String


type PortRangeType
    = PortRangeMin
    | PortRangeMax


encode : SecurityGroupUuid -> SecurityGroupRule -> Encode.Value
encode securityGroupUuid { ethertype, direction, protocol, portRangeMin, portRangeMax, remoteIpPrefix, remoteGroupUuid, description } =
    Encode.object
        [ ( "security_group_rule"
          , [ ( "security_group_id", Encode.string securityGroupUuid ) ]
                |> encodeEthertype ethertype
                |> encodeDirection direction
                |> encodeProtocol protocol
                |> encodePort portRangeMin PortRangeMin
                |> encodePort portRangeMax PortRangeMax
                |> encodeRemoteIpPrefix remoteIpPrefix
                |> encodeRemoteGroupId remoteGroupUuid
                |> encodeDescription description
                |> Encode.object
          )
        ]


encodeDescription : Maybe String -> List ( String, Encode.Value ) -> List ( String, Encode.Value )
encodeDescription maybeDescription object =
    case maybeDescription of
        Just description ->
            ( "description", Encode.string description ) :: object

        Nothing ->
            object


encodeRemoteGroupId : Maybe SecurityGroupRuleUuid -> List ( String, Encode.Value ) -> List ( String, Encode.Value )
encodeRemoteGroupId maybeRemoteGroupId object =
    case maybeRemoteGroupId of
        Just remoteGroupId ->
            ( "remote_group_id", Encode.string remoteGroupId ) :: object

        Nothing ->
            object


encodeRemoteIpPrefix : Maybe String -> List ( String, Encode.Value ) -> List ( String, Encode.Value )
encodeRemoteIpPrefix maybeRemoteIpPrefix object =
    case maybeRemoteIpPrefix of
        Just remoteIpPrefix ->
            ( "remote_ip_prefix", Encode.string remoteIpPrefix ) :: object

        Nothing ->
            object


portRangeToString :
    { a
        | portRangeMin : Maybe Int
        , portRangeMax : Maybe Int
    }
    -> String
portRangeToString { portRangeMin, portRangeMax } =
    case ( portRangeMin, portRangeMax ) of
        ( Just min, Just max ) ->
            if min == max then
                String.fromInt min

            else
                String.fromInt min ++ " - " ++ String.fromInt max

        ( Nothing, Nothing ) ->
            "Any"

        -- These cases of single unbounded ranges shouldn't occur in real life.
        ( Just min, Nothing ) ->
            String.fromInt min ++ " - "

        ( Nothing, Just max ) ->
            " - " ++ String.fromInt max


encodePort : Maybe Int -> PortRangeType -> List ( String, Encode.Value ) -> List ( String, Encode.Value )
encodePort maybePort portRangeType object =
    case maybePort of
        Just portNumber ->
            case portRangeType of
                PortRangeMin ->
                    ( "port_range_min", portNumber |> String.fromInt |> Encode.string ) :: object

                PortRangeMax ->
                    ( "port_range_max", portNumber |> String.fromInt |> Encode.string ) :: object

        Nothing ->
            object


protocolToString : SecurityGroupRuleProtocol -> String
protocolToString protocol =
    case protocol of
        AnyProtocol ->
            "Any"

        ProtocolIcmp ->
            "ICMP"

        ProtocolIcmpv6 ->
            "ICMPv6"

        ProtocolTcp ->
            "TCP"

        ProtocolUdp ->
            "UDP"

        ProtocolAh ->
            "AH"

        ProtocolDccp ->
            "DCCP"

        ProtocolEgp ->
            "EGP"

        ProtocolEsp ->
            "ESP"

        ProtocolGre ->
            "GRE"

        ProtocolIgmp ->
            "IGMP"

        ProtocolIpv6Encap ->
            "IPv6-Encap"

        ProtocolIpv6Frag ->
            "IPv6-Frag"

        ProtocolIpv6Nonxt ->
            "IPv6-Nonxt"

        ProtocolIpv6Opts ->
            "IPv6-Opts"

        ProtocolIpv6Route ->
            "IPv6-Route"

        ProtocolOspf ->
            "OSPF"

        ProtocolPgm ->
            "PGM"

        ProtocolRsvp ->
            "RSVP"

        ProtocolSctp ->
            "SCTP"

        ProtocolUdpLite ->
            "UDPLite"

        ProtocolVrrp ->
            "VRRP"

        UnsupportedProtocol str ->
            str


stringToSecurityGroupRuleProtocol : String -> SecurityGroupRuleProtocol
stringToSecurityGroupRuleProtocol protocol =
    -- forgive mixed case strings like "ICMPv6"
    case String.toLower protocol of
        "any" ->
            AnyProtocol

        "icmp" ->
            ProtocolIcmp

        "icmpv6" ->
            ProtocolIcmpv6

        "ipv6-icmp" ->
            ProtocolIcmpv6

        "tcp" ->
            ProtocolTcp

        "udp" ->
            ProtocolUdp

        "ah" ->
            ProtocolAh

        "dccp" ->
            ProtocolDccp

        "egp" ->
            ProtocolEgp

        "esp" ->
            ProtocolEsp

        "gre" ->
            ProtocolGre

        "igmp" ->
            ProtocolIgmp

        "ipv6-encap" ->
            ProtocolIpv6Encap

        "ipv6-frag" ->
            ProtocolIpv6Frag

        "ipv6-nonxt" ->
            ProtocolIpv6Nonxt

        "ipv6-opts" ->
            ProtocolIpv6Opts

        "ipv6-route" ->
            ProtocolIpv6Route

        "ospf" ->
            ProtocolOspf

        "pgm" ->
            ProtocolPgm

        "rsvp" ->
            ProtocolRsvp

        "sctp" ->
            ProtocolSctp

        "udplite" ->
            ProtocolUdpLite

        "vrrp" ->
            ProtocolVrrp

        _ ->
            UnsupportedProtocol protocol


encodeProtocol : Maybe SecurityGroupRuleProtocol -> List ( String, Encode.Value ) -> List ( String, Encode.Value )
encodeProtocol maybeProtocol object =
    case maybeProtocol of
        Just protocol ->
            let
                protocolString =
                    protocolToString protocol |> String.toLower
            in
            ( "protocol", Encode.string protocolString ) :: object

        Nothing ->
            object


directionToString : SecurityGroupRuleDirection -> String
directionToString direction =
    case direction of
        Ingress ->
            "incoming"

        Egress ->
            "outgoing"

        UnsupportedDirection str ->
            str


stringToSecurityGroupRuleDirection : String -> SecurityGroupRuleDirection
stringToSecurityGroupRuleDirection direction =
    case direction of
        "incoming" ->
            Ingress

        "outgoing" ->
            Egress

        _ ->
            UnsupportedDirection direction


decodeDirection : String -> SecurityGroupRuleDirection
decodeDirection direction =
    case direction of
        "ingress" ->
            Ingress

        "egress" ->
            Egress

        _ ->
            UnsupportedDirection direction


encodeDirection : SecurityGroupRuleDirection -> List ( String, Encode.Value ) -> List ( String, Encode.Value )
encodeDirection direction object =
    ( "direction"
    , Encode.string <|
        case direction of
            Ingress ->
                "ingress"

            Egress ->
                "egress"

            UnsupportedDirection str ->
                str
    )
        :: object


etherTypeToString : SecurityGroupRuleEthertype -> String
etherTypeToString ethertype =
    case ethertype of
        Ipv4 ->
            "IPv4"

        Ipv6 ->
            "IPv6"

        UnsupportedEthertype str ->
            str


stringToSecurityGroupRuleEthertype : String -> SecurityGroupRuleEthertype
stringToSecurityGroupRuleEthertype ethertype =
    case ethertype of
        "IPv4" ->
            Ipv4

        "IPv6" ->
            Ipv6

        _ ->
            UnsupportedEthertype ethertype


encodeEthertype : SecurityGroupRuleEthertype -> List ( String, Encode.Value ) -> List ( String, Encode.Value )
encodeEthertype ethertype object =
    ( "ethertype", Encode.string <| etherTypeToString ethertype ) :: object


securityGroupRuleDecoder : Decode.Decoder SecurityGroupRule
securityGroupRuleDecoder =
    Decode.succeed
        SecurityGroupRule
        |> Pipeline.required "id" Decode.string
        |> Pipeline.required "ethertype" (Decode.string |> Decode.map stringToSecurityGroupRuleEthertype)
        |> Pipeline.required "direction" (Decode.string |> Decode.map decodeDirection)
        |> Pipeline.optional "protocol" (Decode.nullable (Decode.string |> Decode.map stringToSecurityGroupRuleProtocol)) Nothing
        |> Pipeline.optional "port_range_min" (Decode.nullable Decode.int) Nothing
        |> Pipeline.optional "port_range_max" (Decode.nullable Decode.int) Nothing
        |> Pipeline.optional "remote_ip_prefix" (Decode.nullable Decode.string) Nothing
        |> Pipeline.optional "remote_group_id" (Decode.nullable Decode.string) Nothing
        |> Pipeline.optional "remote_address_group_id" (Decode.nullable Decode.string) Nothing
        |> Pipeline.optional "description" (Decode.nullable Decode.string) Nothing

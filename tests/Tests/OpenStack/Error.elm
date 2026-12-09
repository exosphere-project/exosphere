module Tests.OpenStack.Error exposing (decodeSynchronousOpenStackAPIErrorSuite, isExternalGatewayForFloatingIpNotFoundSuite, isQuotaErrorSuite)

import Expect
import Http
import Json.Decode as Decode
import OpenStack.Error as OSError
import OpenStack.Types as OSTypes
import Test exposing (Test, describe, test)


decodeSynchronousOpenStackAPIErrorSuite : Test
decodeSynchronousOpenStackAPIErrorSuite =
    describe "Try decoding JSON body of error messages from OpenStack API"
        [ test "Decode invalid API microversion" <|
            \_ ->
                Expect.equal
                    (Ok <|
                        OSTypes.SynchronousAPIError
                            "Version 4.87 is not supported by the API. Minimum is 2.1 and maximum is 2.65."
                            406
                    )
                    (Decode.decodeString
                        OSError.synchronousErrorJsonDecoder
                        """{
                           "computeFault": {
                             "message": "Version 4.87 is not supported by the API. Minimum is 2.1 and maximum is 2.65.",
                             "code": 406
                           }
                         }"""
                    )
        , test "Decode invalid Nova URL" <|
            \_ ->
                Expect.equal
                    (Ok <|
                        OSTypes.SynchronousAPIError
                            "Instance detailFOOBARBAZ could not be found."
                            404
                    )
                    (Decode.decodeString
                        OSError.synchronousErrorJsonDecoder
                        """{
                                        "itemNotFound": {
                                          "message": "Instance detailFOOBARBAZ could not be found.",
                                          "code": 404
                                        }
                                      }"""
                    )
        ]


isQuotaErrorSuite : Test
isQuotaErrorSuite =
    describe "Tell quota errors from other errors"
        [ test "Nova quota exceeded" <|
            \_ ->
                OSError.isQuotaError
                    """{"forbidden": {"code": 403, "message": "Quota exceeded for cores: Requested 4, but already used 8 of 10 cores"}}"""
                    |> Expect.equal True
        , test "Nova refusing an image-backed server on a zero-disk flavor" <|
            \_ ->
                OSError.isQuotaError
                    """{"forbidden": {"code": 403, "message": "Only volume-backed servers are allowed for flavors with zero disk."}}"""
                    |> Expect.equal False
        ]


isExternalGatewayForFloatingIpNotFoundSuite : Test
isExternalGatewayForFloatingIpNotFoundSuite =
    let
        externalGatewayNotFoundBody =
            """{"NeutronError": {"type": "ExternalGatewayForFloatingIPNotFound", "message": "External network ext-net-uuid is not reachable from subnet subnet-uuid.  Therefore, cannot associate Port port-uuid with a Floating IP.", "detail": ""}}"""
    in
    describe "Tell Neutron's refusal of a floating IP for a subnet with no router to the external network"
        [ test "a 404 naming ExternalGatewayForFloatingIPNotFound" <|
            \_ ->
                OSError.isExternalGatewayForFloatingIpNotFound { error = Http.BadStatus 404, body = externalGatewayNotFoundBody }
                    |> Expect.equal True
        , test "another Neutron 404" <|
            \_ ->
                OSError.isExternalGatewayForFloatingIpNotFound
                    { error = Http.BadStatus 404
                    , body = """{"NeutronError": {"type": "PortNotFound", "message": "Port port-uuid could not be found.", "detail": ""}}"""
                    }
                    |> Expect.equal False
        , test "the same type with another status" <|
            \_ ->
                OSError.isExternalGatewayForFloatingIpNotFound { error = Http.BadStatus 409, body = externalGatewayNotFoundBody }
                    |> Expect.equal False
        , test "a body that isn't Neutron's JSON" <|
            \_ ->
                OSError.isExternalGatewayForFloatingIpNotFound { error = Http.BadStatus 404, body = "Not Found" }
                    |> Expect.equal False
        ]

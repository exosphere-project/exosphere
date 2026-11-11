module Tests.OpenStack.Error exposing (decodeSynchronousOpenStackAPIErrorSuite, isNeutronOverQuotaErrorSuite)

import Expect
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


isNeutronOverQuotaErrorSuite : Test
isNeutronOverQuotaErrorSuite =
    describe "Tell Neutron OverQuota errors from other errors"
        [ test "Neutron OverQuota" <|
            \_ ->
                OSError.isNeutronOverQuotaError
                    """{"NeutronError": {"type": "OverQuota", "message": "Quota exceeded for resources: ['security_group'].", "detail": ""}}"""
                    |> Expect.equal True
        , test "another Neutron error" <|
            \_ ->
                OSError.isNeutronOverQuotaError
                    """{"NeutronError": {"type": "SecurityGroupProtocolRequiredWithPorts", "message": "Must also specify protocol if port range is given.", "detail": ""}}"""
                    |> Expect.equal False
        , test "a Nova quota error" <|
            \_ ->
                OSError.isNeutronOverQuotaError
                    """{"forbidden": {"code": 403, "message": "Quota exceeded for cores: Requested 4, but already used 8 of 10 cores"}}"""
                    |> Expect.equal False
        , test "a body that is not JSON" <|
            \_ ->
                OSError.isNeutronOverQuotaError "502 Bad Gateway"
                    |> Expect.equal False
        ]

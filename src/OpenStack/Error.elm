module OpenStack.Error exposing (ErrorDomain(..), fieldForErrorDomain, isExternalGatewayForFloatingIpNotFound, isNeutronOverQuotaError, isQuotaError, synchronousErrorJsonDecoder)

import Dict
import Http
import Json.Decode as Decode
import OpenStack.Types as OSTypes
import Types.Error exposing (HttpErrorWithBody)


type ErrorDomain
    = NeutronError


fieldForErrorDomain : ErrorDomain -> String
fieldForErrorDomain errorDomain =
    case errorDomain of
        NeutronError ->
            "NeutronError"


synchronousErrorJsonDecoder : Decode.Decoder OSTypes.SynchronousAPIError
synchronousErrorJsonDecoder =
    let
        messageAndCodeDecoder : Decode.Decoder OSTypes.SynchronousAPIError
        messageAndCodeDecoder =
            Decode.map2 OSTypes.SynchronousAPIError
                (Decode.field "message" Decode.string)
                (Decode.field "code" Decode.int)
    in
    Decode.dict messageAndCodeDecoder
        |> Decode.map Dict.values
        |> Decode.map List.head
        |> Decode.andThen
            (\maybeSynchronousAPIError ->
                case maybeSynchronousAPIError of
                    Just e ->
                        Decode.succeed e

                    Nothing ->
                        Decode.fail "Could not find an error message and code in JSON response"
            )


{-| Whether a Neutron error response is of type `OverQuota`, e.g. `{"NeutronError": {"type": "OverQuota", ...}}`.
-}
isNeutronOverQuotaError : String -> Bool
isNeutronOverQuotaError responseBody =
    Decode.decodeString (Decode.at [ fieldForErrorDomain NeutronError, "type" ] Decode.string) responseBody
        == Ok "OverQuota"


{-| Whether an OpenStack API error response is about a quota, e.g. Nova's "Quota exceeded for cores", one of
Nova's other `OverQuota` errors, whose messages start "Maximum number of", e.g. "Maximum number of ports exceeded",
or Nova's count of the project's ports when they already exceed the quota, e.g. "The number of defined ports: 12 is
over the limit: 10".
-}
isQuotaError : String -> Bool
isQuotaError responseBody =
    String.contains "quota" (String.toLower responseBody)
        || (case Decode.decodeString synchronousErrorJsonDecoder responseBody of
                Ok { message } ->
                    String.startsWith "Maximum number of" message
                        || (String.startsWith "The number of defined ports: " message
                                && String.contains " is over the limit: " message
                           )

                Err _ ->
                    False
           )


{-| Whether Neutron refused a floating IP because no router connects the port's subnet to the external network:
neutron-lib's `ExternalGatewayForFloatingIPNotFound`, a `NotFound` that Neutron returns as a 404 with the class
name as the `type` of its `NeutronError` body.
-}
isExternalGatewayForFloatingIpNotFound : HttpErrorWithBody -> Bool
isExternalGatewayForFloatingIpNotFound { error, body } =
    (error == Http.BadStatus 404)
        && (Decode.decodeString (Decode.at [ fieldForErrorDomain NeutronError, "type" ] Decode.string) body
                == Ok "ExternalGatewayForFloatingIPNotFound"
           )

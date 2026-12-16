module Tests.Rest.Keystone exposing (ec2CredentialsDecoderSuite, keystoneUrlSuite)

import Expect
import Http
import Json.Decode as Decode
import Rest.Helpers
import Rest.Keystone as Keystone
import State.Auth
import Test exposing (Test, describe, test)


{-| A real-shape GET /v3/users/<id>/credentials/OS-EC2 list response. The OS-EC2 extension puts
`access`/`secret`/`tenant_id` as TOP-LEVEL fields on each item (not inside a JSON-string `blob`), and
the list spans ALL of the user's projects, extra fields (links, trust\_id, user\_id) must be ignored.
-}
ec2ListJson : String
ec2ListJson =
    """
    { "credentials":
        [ { "user_id": "u1"
          , "tenant_id": "proj-a"
          , "access": "AKIA1"
          , "secret": "s3cr3t1"
          , "trust_id": null
          , "links": { "self": "https://keystone.example/v3/users/u1/credentials/OS-EC2/AKIA1" }
          }
        , { "user_id": "u1"
          , "tenant_id": "proj-b"
          , "access": "AKIA2"
          , "secret": "s3cr3t2"
          , "trust_id": null
          , "links": { "self": "https://keystone.example/v3/users/u1/credentials/OS-EC2/AKIA2" }
          }
        ]
    }
    """


ec2CredentialsDecoderSuite : Test
ec2CredentialsDecoderSuite =
    describe "ec2CredentialsDecoder decodes the OS-EC2 list response"
        [ test "decodes two credentials with access/secret/tenantId, ignoring extra fields" <|
            \_ ->
                case Decode.decodeString Keystone.ec2CredentialsDecoder ec2ListJson of
                    Ok creds ->
                        Expect.equal
                            [ { access = "AKIA1", secret = "s3cr3t1", tenantId = "proj-a" }
                            , { access = "AKIA2", secret = "s3cr3t2", tenantId = "proj-b" }
                            ]
                            creds

                    Err e ->
                        Expect.fail ("expected Ok credentials, got Err: " ++ Decode.errorToString e)
        , test "decodes an empty credentials list to []" <|
            \_ ->
                case Decode.decodeString Keystone.ec2CredentialsDecoder """{ "credentials": [] }""" of
                    Ok creds ->
                        Expect.equal [] creds

                    Err e ->
                        Expect.fail ("expected Ok [], got Err: " ++ Decode.errorToString e)
        ]


keystoneUrlSuite : Test
keystoneUrlSuite =
    let
        retryForResponse status body =
            Keystone.retryOnPort5000 "https://mycloud.example/identity/v3" (Err { error = Http.BadStatus status, body = body })
    in
    describe "Keystone URLs"
        [ test "the v3 path keeps a prefix like DevStack's /identity" <|
            \_ ->
                [ "", "/v3/", "/v3/auth/tokens", "/v2.0", "/identity", "/identity/v3", "/v1/identity/v3" ]
                    |> List.map Rest.Helpers.keystoneV3Path
                    |> Expect.equal [ "/v3", "/v3", "/v3", "/v3", "/identity/v3", "/identity/v3", "/v1/identity/v3" ]
        , test "port 5000 is only guessed for a bare host" <|
            \_ ->
                [ "mycloud.example", "mycloud.example/v3", "https://auth.cloud.ovh.us/", "https://api.pub1.infomaniak.cloud/identity", "https://js2.jetstream-cloud.org:5000/identity/v3" ]
                    |> List.map State.Auth.authUrlWithPortAndVersion
                    |> Expect.equal [ "https://mycloud.example:5000/v3", "https://mycloud.example:5000/v3", "https://auth.cloud.ovh.us/v3", "https://api.pub1.infomaniak.cloud/identity", "https://js2.jetstream-cloud.org:5000/identity/v3" ]
        , test "an http:// URL keeps its protocol, and a bare host keeps a port it gives" <|
            \_ ->
                [ "http://devstack.example/identity", "http://devstack.example", "mycloud.example:8443" ]
                    |> List.map State.Auth.authUrlWithPortAndVersion
                    |> Expect.equal [ "http://devstack.example/identity", "http://devstack.example/v3", "https://mycloud.example:8443/v3" ]
        , test "a Keystone catalog URL keeps its path prefix when /v3 is added" <|
            \_ ->
                [ "https://keystone.example/identity", "https://keystone.example/identity/", "https://keystone.example:5000/identity/v3", "https://keystone.example" ]
                    |> List.map Rest.Helpers.keystoneUrlWithVersion
                    |> Expect.equal [ "https://keystone.example/identity/v3", "https://keystone.example/identity/v3", "https://keystone.example:5000/identity/v3", "https://keystone.example/v3" ]
        , test "a login that misses Keystone at a URL without a port retries on port 5000" <|
            \_ ->
                [ ( "https://mycloud.example/v3", Http.NetworkError )
                , ( "https://mycloud.example/v3", Http.BadStatus 404 )
                , ( "https://mycloud.example/v3", Http.BadStatus 401 )
                , ( "https://mycloud.example:5000/v3", Http.NetworkError )
                ]
                    |> List.map (\( authUrl, httpError ) -> Keystone.retryOnPort5000 authUrl (Err { error = httpError, body = "" }))
                    |> Expect.equal [ Just "https://mycloud.example:5000/v3", Just "https://mycloud.example:5000/v3", Nothing, Nothing ]
        , test "a login that succeeds gets no retry" <|
            \_ ->
                Keystone.retryOnPort5000 "https://mycloud.example/v3" (Ok ())
                    |> Expect.equal Nothing
        , test "through the CORS proxy, the first attempt goes to port 443 and the retry to port 5000" <|
            \_ ->
                let
                    authUrl =
                        "https://mycloud.example/identity"
                in
                [ Just authUrl
                , Keystone.retryOnPort5000 authUrl (Err { error = Http.NetworkError, body = "" })
                ]
                    |> List.map (Maybe.map (Rest.Helpers.proxyifyRequest "https://proxy.example/proxy"))
                    |> Expect.equal
                        [ Just ( "https://proxy.example/proxy/identity", [ Http.header "exo-proxy-orig-host" "mycloud.example", Http.header "exo-proxy-orig-port" "443" ] )
                        , Just ( "https://proxy.example/proxy/identity", [ Http.header "exo-proxy-orig-host" "mycloud.example", Http.header "exo-proxy-orig-port" "5000" ] )
                        ]
        , test "a Keystone error ends the login on the original port" <|
            \_ ->
                [ retryForResponse 404 """{"error":{"code":404,"title":"Not Found","message":"Could not find Application Credential."}}"""
                , retryForResponse 503 """{"error":{"code":503,"title":"Service Unavailable","message":"Keystone is unavailable."}}"""
                ]
                    |> Expect.equal [ Nothing, Nothing ]
        , test "an HTML error from a web server or gateway still allows the port 5000 retry" <|
            \_ ->
                [ retryForResponse 404 "<html>Not Found</html>"
                , retryForResponse 502 "<html>Bad Gateway</html>"
                ]
                    |> Expect.equal (List.repeat 2 (Just "https://mycloud.example:5000/identity/v3"))
        , test "when the retry misses Keystone too, the first attempt's error is reported" <|
            \_ ->
                let
                    firstError =
                        { error = Http.BadStatus 404, body = "<html><h1>404 Not Found</h1></html>" }

                    keystoneAnswer =
                        { error = Http.BadStatus 401, body = """{"error": {"code": 401, "message": "The request you have made requires authentication.", "title": "Unauthorized"}}""" }
                in
                [ Keystone.reportFirstMiss (Just firstError) (Err { error = Http.NetworkError, body = "" })
                , Keystone.reportFirstMiss (Just firstError) (Err keystoneAnswer)
                , Keystone.reportFirstMiss Nothing (Err { error = Http.NetworkError, body = "" })
                , Keystone.reportFirstMiss (Just firstError) (Ok ())
                ]
                    |> Expect.equal [ Err firstError, Err keystoneAnswer, Err { error = Http.NetworkError, body = "" }, Ok () ]
        ]

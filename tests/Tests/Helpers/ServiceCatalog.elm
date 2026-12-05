module Tests.Helpers.ServiceCatalog exposing (serviceCatalogCinderSuite)

import Expect
import Helpers.Helpers as Helpers
import OpenStack.Types as OSTypes
import Test exposing (Test, describe, test)


service : String -> String -> OSTypes.Service
service type_ url =
    { name = type_
    , type_ = type_
    , endpoints = [ { interface = OSTypes.Public, url = url, regionId = "RegionOne" } ]
    }


{-| Every service Exosphere requires except Cinder.
-}
catalogWithoutCinder : OSTypes.ServiceCatalog
catalogWithoutCinder =
    [ service "image" "https://glance.example.com"
    , service "identity" "https://keystone.example.com/v3"
    , service "compute" "https://nova.example.com/v2.1"
    , service "network" "https://neutron.example.com"
    ]


serviceCatalogCinderSuite : Test
serviceCatalogCinderSuite =
    let
        cinderUrl catalog =
            Helpers.serviceCatalogToEndpoints catalog Nothing
                |> Result.map .cinder
    in
    describe "serviceCatalogToEndpoints finds Cinder"
        [ test "listed as volumev3" <|
            \_ ->
                cinderUrl (service "volumev3" "https://cinder.example.com/v3" :: catalogWithoutCinder)
                    |> Expect.equal (Ok "https://cinder.example.com/v3")
        , test "listed only as block-storage" <|
            \_ ->
                cinderUrl (service "block-storage" "https://cinder.example.com/volume/v3" :: catalogWithoutCinder)
                    |> Expect.equal (Ok "https://cinder.example.com/volume/v3")
        , test "listed as both, volumev3 wins" <|
            \_ ->
                cinderUrl
                    (service "block-storage" "https://block-storage.example.com/v3"
                        :: service "volumev3" "https://volumev3.example.com/v3"
                        :: catalogWithoutCinder
                    )
                    |> Expect.equal (Ok "https://volumev3.example.com/v3")
        , test "not listed is an error naming cinder" <|
            \_ ->
                cinderUrl catalogWithoutCinder
                    |> Result.mapError (String.startsWith "Could not locate URL(s) in service catalog for the following service(s): cinder")
                    |> Expect.equal (Err True)
        ]

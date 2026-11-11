module Tests.Orchestration.Helpers exposing (pollRDPPSuite)

import Expect
import Helpers.RemoteDataPlusPlus as RDPP
import Orchestration.Helpers exposing (pollRDPP)
import Test exposing (Test, describe, test)
import Time


pollRDPPSuite : Test
pollRDPPSuite =
    let
        at seconds =
            Time.millisToPosix (seconds * 1000)

        interval =
            15000

        dataAt seconds =
            RDPP.DoHave "data" (at seconds)

        withData seconds refreshStatus =
            RDPP.RemoteDataPlusPlus (dataAt seconds) refreshStatus

        errorAt seconds =
            RDPP.NotLoading (Just ( "error", at seconds ))
    in
    describe "pollRDPP"
        [ test "polls when there is nothing yet" <|
            \_ ->
                pollRDPP (RDPP.RemoteDataPlusPlus RDPP.DontHave (RDPP.NotLoading Nothing)) (at 100) interval
                    |> Expect.equal True
        , test "doesn't poll while a request is in flight" <|
            \_ ->
                pollRDPP (withData 0 RDPP.Loading) (at 100) interval
                    |> Expect.equal False
        , test "waits the interval after data arrives" <|
            \_ ->
                pollRDPP (withData 100 (RDPP.NotLoading Nothing)) (at 110) interval
                    |> Expect.equal False
        , test "polls once data is older than the interval" <|
            \_ ->
                pollRDPP (withData 100 (RDPP.NotLoading Nothing)) (at 116) interval
                    |> Expect.equal True
        , test "waits the interval after an error when there is no data" <|
            \_ ->
                pollRDPP (RDPP.RemoteDataPlusPlus RDPP.DontHave (errorAt 100)) (at 110) interval
                    |> Expect.equal False
        , test "waits the interval after an error even when older data exists" <|
            \_ ->
                pollRDPP (withData 0 (errorAt 100)) (at 110) interval
                    |> Expect.equal False
        , test "polls again once the interval after an error has passed" <|
            \_ ->
                pollRDPP (withData 0 (errorAt 100)) (at 116) interval
                    |> Expect.equal True
        ]

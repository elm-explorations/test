module Tests exposing (all)

import Expect exposing (Expectation)
import FloatWithinTests exposing (floatWithinTests)
import Fuzz exposing (..)
import FuzzerTests exposing (fuzzerTests)
import Helpers exposing (..)
import Random
import RandomRunTests
import RunnerTests
import RuntimeExceptionTests
import ShrinkingChallengeTests exposing (shrinkingChallenges)
import Test exposing (..)
import Test.Html.EventTests
import Test.Html.ExampleAppTests
import Test.Html.Query.CustomNodeTests
import Test.Html.Query.MarkdownTests
import Test.Html.QueryTests
import Test.Html.SelectorTests
import Test.Runner
import Test.Runner.Failure exposing (Reason)


all : Test
all =
    Test.concat
        [ readmeExample
        , regressions
        , testTests
        , expectationTests
        , fuzzerTests
        , floatWithinTests
        , RunnerTests.all
        , RuntimeExceptionTests.all
        , elmHtmlTests
        , shrinkingChallenges
        , RandomRunTests.all

        -- , PerformanceRegressionTests.all -- these are intentionally uncaught failing tests
        ]


elmHtmlTests : Test
elmHtmlTests =
    describe "elm-html-test"
        [ Test.Html.QueryTests.all
        , Test.Html.Query.MarkdownTests.all
        , Test.Html.Query.CustomNodeTests.all
        , Test.Html.SelectorTests.all
        , Test.Html.EventTests.all
        , Test.Html.ExampleAppTests.all
        ]


readmeExample : Test
readmeExample =
    describe "The String module"
        [ describe "String.reverse"
            [ test "has no effect on a palindrome" <|
                \_ ->
                    let
                        palindrome =
                            "hannah"
                    in
                    Expect.equal palindrome (String.reverse palindrome)
            , test "reverses a known string" <|
                \_ ->
                    "ABCDEFG"
                        |> String.reverse
                        |> Expect.equal "GFEDCBA"
            , fuzz "restores the original string if you run it again" string <|
                \randomlyGeneratedString ->
                    randomlyGeneratedString
                        |> String.reverse
                        |> String.reverse
                        |> Expect.equal randomlyGeneratedString
            ]
        ]


expectationTests : Test
expectationTests =
    describe "Expectations"
        [ describe "Expect.err"
            [ test "passes on Err _" <|
                \_ ->
                    Err 12 |> Expect.err
            , test "passes on Ok _" <|
                \_ ->
                    Ok 12
                        |> Expect.err
                        |> expectToFail
            ]
        , describe "Expect.all"
            [ test "fails with empty list" <|
                \_ ->
                    Expect.all []
                        |> expectToFail
            ]
        , describe "Expect.oneOf"
            [ test "fails with empty list" <|
                \_ ->
                    Expect.oneOf []
                        |> expectToFail
            , test "passes if the subject satisfies at least one of the expectations" <|
                \_ ->
                    let
                        user =
                            { isPremiumMember = False
                            , cartTotal = 75
                            , coupon = Nothing
                            }
                    in
                    Expect.oneOf
                        [ user.isPremiumMember |> Expect.equal True
                        , user.cartTotal |> Expect.atLeast 50
                        , user.coupon |> Expect.notEqual Nothing
                        ]
            , test "fails if the subject satisfies none of the expectations" <|
                \_ ->
                    let
                        user =
                            { isPremiumMember = False
                            , cartTotal = 10
                            , coupon = Nothing
                            }
                    in
                    Expect.oneOf
                        [ user.isPremiumMember |> Expect.equal True
                        , user.cartTotal |> Expect.atLeast 50
                        , user.coupon |> Expect.notEqual Nothing
                        ]
                        |> expectToFail
            , test "reports every failed expectation when none pass" <|
                \_ ->
                    let
                        user =
                            { isPremiumMember = False
                            , cartTotal = 10
                            , coupon = Nothing
                            }

                        checks =
                            [ user.isPremiumMember |> Expect.equal True
                            , user.cartTotal |> Expect.atLeast 50
                            , user.coupon |> Expect.notEqual Nothing
                            ]
                    in
                    case Test.Runner.getFailureReason (Expect.oneOf checks) of
                        Just { reason } ->
                            case reason of
                                Test.Runner.Failure.Multiple failures ->
                                    List.length failures
                                        |> Expect.equal (List.length checks)

                                _ ->
                                    Expect.fail "expected a Multiple reason"

                        Nothing ->
                            Expect.fail "expected a failure"
            , test "Nested oneOf is flattened" <|
                \() ->
                    let
                        expectation : Expectation
                        expectation =
                            Expect.oneOf
                                [ 1 |> Expect.equal 2
                                , Expect.oneOf
                                    [ 2 |> Expect.equal 3
                                    , 3 |> Expect.equal 4
                                    ]
                                , 4 |> Expect.equal 5
                                ]

                        isMultiple : Reason -> Bool
                        isMultiple reason =
                            case reason of
                                Test.Runner.Failure.Multiple _ ->
                                    True

                                _ ->
                                    False
                    in
                    case Test.Runner.getFailureReason expectation of
                        Just { reason } ->
                            case reason of
                                Test.Runner.Failure.Multiple failures ->
                                    Expect.all
                                        [ failures |> List.length |> Expect.equal 4
                                        , failures |> List.any (.reason >> isMultiple) |> Expect.equal False
                                        ]

                                _ ->
                                    Expect.fail "Expected a Multiple reason"

                        Nothing ->
                            Expect.fail "expected a failure"
            ]
        , describe "Expect.equal"
            [ test "fails when equating two floats (see #230)" <|
                \_ ->
                    1.41
                        |> Expect.equal 1.41
                        |> expectToFail
            , test "fails when equating two infinite floats" <|
                \_ ->
                    (1 / 0)
                        |> Expect.equal (1 / 0)
                        |> expectToFail
            , test "succeeds when equating two ints" <|
                \_ -> 141 |> Expect.equal 141
            , test "succeeds when equating a custom type variant named Infinity (see #23)" <|
                \_ -> Infinity |> Expect.equal Infinity
            ]
        , describe "Expect.notEqual"
            [ test "fails when comparing two infinite floats" <|
                \_ ->
                    (1 / 0)
                        |> Expect.notEqual (-1 / 0)
                        |> expectToFail
            , test "succeeds when comparing a custom type variant named Infinity with another variant (see #23)" <|
                \_ -> Infinity |> Expect.notEqual Finite
            ]

        -- , describe "Expect.equal on unicode strings should show pretty output"
        --     [ test "ascii" <|
        --         \_ -> "😻🙀👻" |> Expect.equal "🙀👻😻🙈"
        --     , test "ascii space vs nbsp" <|
        --         \_ -> "asd qwe" |> Expect.equal "asd\u{00a0}qwe"
        --     , test "ascii only" <|
        --         \_ -> "asd qwe" |> Expect.equal "asd dwe"
        --     , test "newline diff" <|
        --         \_ -> "first\u{000a}second" |> Expect.equal "first\r\nsecond"
        --     , test "long lines" <|
        --         \_ -> "Lorem ipsum dolor sit amet, consectetur adipiscing elit. Quisque in scelerisque arcu. Curabitur cursus efficitur turpis sed porttitor. Class aptent taciti sociosqu ad litora torquent per conubia nostra, per inceptos himenaeos. Nunc eu cursus ex. Proin accumsan quam quis dui semper finibus. Nunc vel nibh at tellus finibus rhoncus eu eget dolor. Sed eget neque ut lorem imperdiet fermentum. 😻 Morbi iaculis ante euismod, vulputate velit ut, varius velit. Nulla tempus dapibus mattis. In tempus, nisi a porta lobortis, nulla lacus iaculis quam, vel euismod magna risus at tortor. Integer porta urna odio. Nulla pellentesque dictum maximus. Donec auctor urna nec tortor imperdiet varius." |> Expect.equal "Lorem ipsum dolor sit amet, consectetur adipiscing elit. Quisque in scelerisque arcu. Curabitur cursus efficitur turpis sed porttitor. Class aptent taciti sociosqu ad litora torquent per conubia nostra, per inceptos himenaeos. Nunc eu cursus ex. Proin accumsan quam quis dui semper finibus. Nunc vel nibh at tellus finibus rhoncus eu eget dolor. Sed eget neque ut lorem imperdiet fermentum. Morbi iaculis ante euismod, vulputate velit ut, varius velit. Nulla tempus dapibus mattis. In tempus, nisi a porta lobortis, nulla lacus iaculis quam, vel euismod magna risus at tortor. Integer porta urna odio. Nulla pellentesque dictum maximus. Donec auctor urna nec tortor imperdiet varius."
        --     ]
        ]


{-| `Debug.toString` renders `Infinity` the same way as it renders the `Float`
`1 / 0`, which used to make `Expect.equal` reject it as a float.
-}
type Magnitude
    = Infinity
    | Finite


regressions : Test
regressions =
    describe "regression tests"
        [ fuzz "for elm-community/elm-test #39" (intRange 1 32) <|
            \positiveInt ->
                positiveInt
                    |> Expect.greaterThan 0
        , test "for elm-community/elm-test #127" <|
            {- If fuzz tests actually run 100 times, then asserting that no number
               in 1..8 equals 5 fails with 0.999998 probability. If they only run
               once, or stop after a duplicate due to #127, then it's much more
               likely (but not guaranteed) that the 5 won't turn up. See #128.
               (Issue numbers refer to elm-community/elm-test.)
            -}
            \() ->
                fuzz "fuzz tests run 100 times"
                    (intRange 1 8)
                    (Expect.notEqual 5)
                    |> expectTestToFail
        , test "the String.reverse bug that prevented us from releasing unicode string fuzzers in August 2017 is now fixed" <|
            -- if characters that span more than one utf-16 character work, this version of the unicode string fuzzer is good to go
            \() -> "🔥" |> String.reverse |> Expect.equal "🔥"

        {-
           , test "String.reverse implements unicode string reversing correctly" <|
               -- String.reverse still doesn't properly implement unicode string reversing, so combining emojis like skin tones or families break
               -- Here's a test that should pass, since these emoji families are supposed to be counted as single elements when reversing the string. When I'm writing this, I instead get a per-character string reversal, which renders as four emojis after each other "👦👦👩👩" (plus a bunch of non-printable characters in-between).
               \() -> "👩‍👩‍👦‍👦" |> String.reverse |> Expect.equal "👩‍👩‍👦‍👦"
        -}
        ]


testTests : Test
testTests =
    describe "functions that create tests"
        [ describe "describe"
            [ test "fails with empty list" <|
                \() ->
                    describe "x" []
                        |> expectTestToFail
            , test "fails with empty description" <|
                \() ->
                    describe "" [ test "x" expectPass ]
                        |> expectTestToFail
            ]
        , describe "test"
            [ test "fails with empty name" <|
                \() ->
                    test "" expectPass
                        |> expectTestToFail
            ]
        , describe "fuzz"
            [ test "fails with empty name" <|
                \() ->
                    fuzz "" Fuzz.bool expectPass
                        |> expectTestToFail
            ]
        , describe "fuzzWith"
            [ test "fails with fewer than 1 run" <|
                \() ->
                    fuzzWith "nonpositive"
                        { runs = 0, distribution = noDistribution }
                        Fuzz.bool
                        expectPass
                        |> expectTestToFail
            , test "fails with empty name" <|
                \() ->
                    fuzzWith ""
                        { runs = 1, distribution = noDistribution }
                        Fuzz.bool
                        expectPass
                        |> expectTestToFail
            ]
        , describe "fuzzWithExamples"
            [ test "fails with fewer than 1 run" <|
                \() ->
                    fuzzWithExamples "nonpositive"
                        { runs = 0, distribution = noDistribution }
                        Fuzz.bool
                        []
                        expectPass
                        |> expectTestToFail
            , test "fails with empty name" <|
                \() ->
                    fuzzWithExamples ""
                        { runs = 1, distribution = noDistribution }
                        Fuzz.bool
                        []
                        expectPass
                        |> expectTestToFail
            , test "fails with empty sub name" <|
                \() ->
                    fuzzWithExamples "x"
                        { runs = 1, distribution = noDistribution }
                        Fuzz.int
                        [ ( "", 987461349871874 ) ]
                        (\n -> n |> Expect.equal 987461349871874)
                        |> expectTestToFail
            ]
        , describe "Test.todo"
            [ test "causes test failure" <|
                \() ->
                    todo "a TODO test fails"
                        |> expectTestToFail
            , test "Passes are not TODO"
                (\_ -> Expect.pass |> Test.Runner.isTodo |> Expect.equal False)
            , test "Simple failures are not TODO" <|
                \_ ->
                    Expect.fail "reason" |> Test.Runner.isTodo |> Expect.equal False
            ]
        , describe "parameterized"
            [ test "fails with empty list" <|
                \() ->
                    parameterized "x" [] (\n -> test (String.fromInt n) expectPass)
                        |> expectTestToFail
            , test "fails with empty description" <|
                \() ->
                    parameterized "" [ 1 ] (\n -> test (String.fromInt n) expectPass)
                        |> expectTestToFail
            , test "fails with whitespace-only description" <|
                \() ->
                    parameterized "   " [ 1 ] (\n -> test (String.fromInt n) expectPass)
                        |> expectTestToFail
            , test "fails when generated tests have duplicate names" <|
                \() ->
                    parameterized "outer" [ 1, 2 ] (\_ -> test "dup" expectPass)
                        |> expectTestToFail
            , test "fails when it contains the same name as a child test" <|
                \() ->
                    parameterized "dup" [ 1 ] (\_ -> test "dup" expectPass)
                        |> expectTestToFail
            , test "passes when all cases pass" <|
                \() ->
                    let
                        testCases : List ( Int, Int, Int )
                        testCases =
                            [ ( 1, 1, 2 )
                            , ( 5, 0, 5 )
                            ]

                        testCase : ( Int, Int, Int ) -> Test
                        testCase ( a, b, expectedSum ) =
                            test (Debug.toString ( a, b )) <|
                                \() ->
                                    (a + b)
                                        |> Expect.equal expectedSum
                    in
                    parameterized "addition" testCases testCase
                        |> expectTestToPass
            , test "fails when a case fails" <|
                \() ->
                    parameterized "x" [ 1 ] (\_ -> test "case" (\() -> Expect.fail "oops"))
                        |> expectTestToFail
            , test "fails when any of several cases fails" <|
                \() ->
                    parameterized "x"
                        [ 1, 2 ]
                        (\n ->
                            if n == 1 then
                                test "one" expectPass

                            else
                                test "two" (\() -> Expect.fail "oops")
                        )
                        |> expectTestToPass
                        |> expectToFail
            , test "groups each case under the outer description" <|
                \() ->
                    let
                        suite =
                            parameterized "outer"
                                [ 1, 2 ]
                                (\n -> test ("case " ++ String.fromInt n) expectPass)
                    in
                    case Test.Runner.fromTest 100 (Random.initialSeed 123) suite of
                        Test.Runner.Plain runners ->
                            List.map .labels runners
                                |> Expect.equal
                                    [ [ "case 1", "outer" ]
                                    , [ "case 2", "outer" ]
                                    ]

                        Test.Runner.Only _ ->
                            Expect.fail "Expected Plain runners, got Only"

                        Test.Runner.Skipping _ ->
                            Expect.fail "Expected Plain runners, got Skipping"

                        Test.Runner.Invalid msg ->
                            Expect.fail ("Expected Plain runners, got Invalid: " ++ msg)
            ]
        , identicalNamesAreRejectedTests
        ]


identicalNamesAreRejectedTests : Test
identicalNamesAreRejectedTests =
    describe "Identically-named sibling and parent/child tests fail"
        [ test "a describe with two identically named children" <|
            \() ->
                describe "x"
                    [ test "foo" expectPass
                    , test "foo" expectPass
                    ]
                    |> expectTestToFail
        , test "a describe with the same name as a child test" <|
            \() ->
                describe "A"
                    [ test "A" expectPass ]
                    |> expectTestToFail
        , test "a describe with the same name as a child describe fails" <|
            \() ->
                describe "A"
                    [ describe "A"
                        [ test "x" expectPass ]
                    ]
                    |> expectTestToFail
        , test "a describe with the same name as a sibling describe fails" <|
            \() ->
                Test.concat
                    [ describe "A" [ test "x" expectPass ]
                    , describe "A" [ test "y" expectPass ]
                    ]
                    |> expectTestToFail
        , test "a describe with the same name as a de facto sibling describe fails" <|
            \() ->
                Test.concat
                    [ Test.concat
                        [ describe "A" [ test "x" expectPass ]
                        ]
                    , describe "A" [ test "y" expectPass ]
                    ]
                    |> expectTestToFail
        , test "a describe with the same name as a de facto sibling describe fails (2)" <|
            \() ->
                Test.concat
                    [ Test.concat
                        [ describe "A" [ test "x" expectPass ]
                        ]
                    , Test.concat
                        [ describe "A" [ test "y" expectPass ]
                        ]
                    ]
                    |> expectTestToFail
        ]

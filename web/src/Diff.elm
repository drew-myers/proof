module Diff exposing
    ( DiffLine(..)
    , Side(..)
    , diffLines
    , lineAnchor
    , lineText
    , newLineNum
    , newLines
    , oldLineNum
    , splitLines
    )

import Array exposing (Array)
import Dict exposing (Dict)


type Side
    = OldSide
    | NewSide


type DiffLine
    = Context Int Int String
    | Removed Int String
    | Added Int String


lineAnchor : DiffLine -> ( Side, Int )
lineAnchor line =
    case line of
        Context _ newNum _ ->
            ( NewSide, newNum )

        Removed oldNum _ ->
            ( OldSide, oldNum )

        Added newNum _ ->
            ( NewSide, newNum )


lineText : DiffLine -> String
lineText line =
    case line of
        Context _ _ txt ->
            txt

        Removed _ txt ->
            txt

        Added _ txt ->
            txt


oldLineNum : DiffLine -> Maybe Int
oldLineNum line =
    case line of
        Context n _ _ ->
            Just n

        Removed n _ ->
            Just n

        Added _ _ ->
            Nothing


newLineNum : DiffLine -> Maybe Int
newLineNum line =
    case line of
        Context _ n _ ->
            Just n

        Removed _ _ ->
            Nothing

        Added n _ ->
            Just n


splitLines : String -> Array String
splitLines raw =
    let
        normalized =
            raw
                |> String.replace "\u{000D}\n" "\n"
                |> String.replace "\u{000D}" "\n"
    in
    if String.isEmpty normalized then
        Array.empty

    else
        let
            trimmed =
                if String.endsWith "\n" normalized then
                    String.dropRight 1 normalized

                else
                    normalized
        in
        trimmed
            |> String.split "\n"
            |> Array.fromList


newLines : String -> List DiffLine
newLines content =
    splitLines content
        |> Array.toIndexedList
        |> List.map (\( idx, txt ) -> Context (idx + 1) (idx + 1) txt)


diffLines : String -> String -> List DiffLine
diffLines before after =
    let
        oldArr =
            splitLines before

        newArr =
            splitLines after

        oldLen =
            Array.length oldArr

        newLen =
            Array.length newArr

        prefixLen =
            countCommonPrefix oldArr newArr 0

        suffixLen =
            countCommonSuffix oldArr newArr prefixLen 0

        prefix =
            List.range 0 (prefixLen - 1)
                |> List.filterMap
                    (\i ->
                        Array.get i oldArr
                            |> Maybe.map (\txt -> Context (i + 1) (i + 1) txt)
                    )

        oldMid =
            Array.slice prefixLen (oldLen - suffixLen) oldArr

        newMid =
            Array.slice prefixLen (newLen - suffixLen) newArr

        middle =
            diffMiddle oldMid newMid (prefixLen + 1) (prefixLen + 1)

        oldSuffixStart =
            oldLen - suffixLen

        newSuffixStart =
            newLen - suffixLen

        suffix =
            List.range 0 (suffixLen - 1)
                |> List.filterMap
                    (\offset ->
                        Array.get (oldSuffixStart + offset) oldArr
                            |> Maybe.map
                                (\txt ->
                                    Context (oldSuffixStart + offset + 1) (newSuffixStart + offset + 1) txt
                                )
                    )
    in
    prefix ++ middle ++ suffix


countCommonPrefix : Array String -> Array String -> Int -> Int
countCommonPrefix oldArr newArr idx =
    case ( Array.get idx oldArr, Array.get idx newArr ) of
        ( Just a, Just b ) ->
            if a == b then
                countCommonPrefix oldArr newArr (idx + 1)

            else
                idx

        _ ->
            idx


countCommonSuffix : Array String -> Array String -> Int -> Int -> Int
countCommonSuffix oldArr newArr prefixLen count =
    let
        oldIdx =
            Array.length oldArr - 1 - count

        newIdx =
            Array.length newArr - 1 - count
    in
    if oldIdx < prefixLen || newIdx < prefixLen then
        count

    else
        case ( Array.get oldIdx oldArr, Array.get newIdx newArr ) of
            ( Just a, Just b ) ->
                if a == b then
                    countCommonSuffix oldArr newArr prefixLen (count + 1)

                else
                    count

            _ ->
                count


diffMiddle : Array String -> Array String -> Int -> Int -> List DiffLine
diffMiddle oldArr newArr oldBase newBase =
    let
        n =
            Array.length oldArr

        m =
            Array.length newArr
    in
    if n == 0 && m == 0 then
        []

    else if n == 0 then
        Array.toIndexedList newArr
            |> List.map (\( j, txt ) -> Added (newBase + j) txt)

    else if m == 0 then
        Array.toIndexedList oldArr
            |> List.map (\( i, txt ) -> Removed (oldBase + i) txt)

    else
        let
            -- Cap edit distance so two huge unrelated buffers never stall the browser.
            maxD =
                min (n + m) 1500
        in
        let
            fallback () =
                let
                    removed =
                        Array.toIndexedList oldArr
                            |> List.map (\( i, txt ) -> Removed (oldBase + i) txt)

                    added =
                        Array.toIndexedList newArr
                            |> List.map (\( j, txt ) -> Added (newBase + j) txt)
                in
                removed ++ added
        in
        if abs (n - m) > maxD then
            fallback ()

        else
            case myersSearch oldArr newArr n m maxD 0 (Dict.singleton 1 0) [] of
                Just trace ->
                    backtrackMyers oldArr newArr oldBase newBase n m trace []
                        |> groupRemovalsBeforeAdditions

                Nothing ->
                    fallback ()


myersSearch :
    Array String
    -> Array String
    -> Int
    -> Int
    -> Int
    -> Int
    -> Dict Int Int
    -> List ( Int, Dict Int Int )
    -> Maybe (List ( Int, Dict Int Int ))
myersSearch oldArr newArr n m maxD d prevV trace =
    if d > maxD then
        Nothing

    else
        let
            ( nextV, reachedEnd ) =
                stepDiagonals oldArr newArr n m d -d prevV prevV False

            nextTrace =
                ( d, prevV ) :: trace
        in
        if reachedEnd then
            Just nextTrace

        else
            myersSearch oldArr newArr n m maxD (d + 1) nextV nextTrace


stepDiagonals :
    Array String
    -> Array String
    -> Int
    -> Int
    -> Int
    -> Int
    -> Dict Int Int
    -> Dict Int Int
    -> Bool
    -> ( Dict Int Int, Bool )
stepDiagonals oldArr newArr n m d k prevV curV found =
    if k > d || found then
        ( curV, found )

    else
        let
            xDown =
                Maybe.withDefault 0 (Dict.get (k + 1) prevV)

            xRight =
                Maybe.withDefault 0 (Dict.get (k - 1) prevV)

            startX =
                if k == -d || (k /= d && xRight < xDown) then
                    xDown

                else
                    xRight + 1

            startY =
                startX - k

            ( endX, endY ) =
                followSnake oldArr newArr n m startX startY

            updatedV =
                Dict.insert k endX curV

            done =
                endX >= n && endY >= m
        in
        stepDiagonals oldArr newArr n m d (k + 2) prevV updatedV done


followSnake : Array String -> Array String -> Int -> Int -> Int -> Int -> ( Int, Int )
followSnake oldArr newArr n m x y =
    if x < n && y < m && Array.get x oldArr == Array.get y newArr then
        followSnake oldArr newArr n m (x + 1) (y + 1)

    else
        ( x, y )


backtrackMyers :
    Array String
    -> Array String
    -> Int
    -> Int
    -> Int
    -> Int
    -> List ( Int, Dict Int Int )
    -> List DiffLine
    -> List DiffLine
backtrackMyers oldArr newArr oldBase newBase x y trace acc =
    case trace of
        [] ->
            acc

        ( d, prevV ) :: rest ->
            let
                k =
                    x - y

                xDown =
                    Maybe.withDefault 0 (Dict.get (k + 1) prevV)

                xRight =
                    Maybe.withDefault 0 (Dict.get (k - 1) prevV)

                prevK =
                    if k == -d || (k /= d && xRight < xDown) then
                        k + 1

                    else
                        k - 1

                prevX =
                    Maybe.withDefault 0 (Dict.get prevK prevV)

                prevY =
                    prevX - prevK

                ( snakeX, snakeY, withSnake ) =
                    collectSnake oldArr newArr oldBase newBase x y prevX prevY acc
            in
            if d == 0 then
                withSnake

            else if snakeX == prevX then
                let
                    addedLine =
                        Array.get prevY newArr
                            |> Maybe.map (\txt -> Added (newBase + prevY) txt :: withSnake)
                            |> Maybe.withDefault withSnake
                in
                backtrackMyers oldArr newArr oldBase newBase prevX prevY rest addedLine

            else
                let
                    removedLine =
                        Array.get prevX oldArr
                            |> Maybe.map (\txt -> Removed (oldBase + prevX) txt :: withSnake)
                            |> Maybe.withDefault withSnake
                in
                backtrackMyers oldArr newArr oldBase newBase prevX prevY rest removedLine


collectSnake :
    Array String
    -> Array String
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> Int
    -> List DiffLine
    -> ( Int, Int, List DiffLine )
collectSnake oldArr newArr oldBase newBase x y prevX prevY acc =
    if x > prevX && y > prevY then
        let
            nx =
                x - 1

            ny =
                y - 1

            nextAcc =
                Array.get nx oldArr
                    |> Maybe.map (\txt -> Context (oldBase + nx) (newBase + ny) txt :: acc)
                    |> Maybe.withDefault acc
        in
        collectSnake oldArr newArr oldBase newBase nx ny prevX prevY nextAcc

    else
        ( x, y, acc )


groupRemovalsBeforeAdditions : List DiffLine -> List DiffLine
groupRemovalsBeforeAdditions lines =
    -- Within any contiguous run of edits (no Context lines), list Removed before Added.
    let
        flush removedRev addedRev outRev =
            addedRev ++ removedRev ++ outRev

        step line ( removedRev, addedRev, outRev ) =
            case line of
                Context _ _ _ ->
                    ( [], [], line :: flush removedRev addedRev outRev )

                Removed _ _ ->
                    ( line :: removedRev, addedRev, outRev )

                Added _ _ ->
                    ( removedRev, line :: addedRev, outRev )

        ( remEnd, addEnd, accEnd ) =
            List.foldl step ( [], [], [] ) lines
    in
    flush remEnd addEnd accEnd |> List.reverse

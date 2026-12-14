module Gadget.Adapter.Form.Control exposing
    ( Control, sandbox, element, advanced, label, customLabels
    , Router, routeToApp, routeToForm, routeToSelf
    , unit, bool, int, float, char, string
    , pair, triple
    , RecordBuilder, record, field, endRecord
    , CustomBuilder, custom, variant0, variant1, variant2, endCustom
    , fromGadget, toGadget, mapGadget
    )

{-|

@docs Control, sandbox, element, advanced, label, customLabels
@docs Router, routeToApp, routeToForm, routeToSelf
@docs unit, bool, int, float, char, string
@docs pair, triple
@docs RecordBuilder, record, field, endRecord
@docs CustomBuilder, custom, variant0, variant1, variant2, endCustom
@docs fromGadget, toGadget, mapGadget

-}

import Dict
import Dict.Extra
import Gadget as G
import Gadget.Adapter.Form.Internal.Control as C
import Gadget.Adapter.Form.Internal.Form as F
import Gadget.Adapter.Form.Internal.Types as I
import Gadget.IR as IR
import Html as H


type alias Control formMsg appMsg output =
    I.Control formMsg appMsg output


type RecordBuilder input output formMsg appMsg
    = RecordBuilder ( G.RecordGadgetBuilder input output, I.Overrides formMsg appMsg )


type CustomBuilder input hasAtLeastOneVariant output formMsg appMsg
    = CustomBuilder ( G.CustomGadgetBuilder input hasAtLeastOneVariant output, I.Overrides formMsg appMsg )


type alias Router controlMsg formMsg appMsg =
    C.Send controlMsg formMsg appMsg


routeToSelf : controlMsg -> C.Send controlMsg formMsg appMsg
routeToSelf =
    C.toSelf


routeToApp : appMsg -> C.Send controlMsg formMsg appMsg
routeToApp =
    C.toApp


routeToForm : formMsg -> C.Send controlMsg formMsg appMsg
routeToForm =
    C.toForm


fromGadget : G.Gadget output -> Control formMsg appMsg output
fromGadget gadget =
    I.Control ( gadget, Dict.empty )


mapGadget : (IR.Gadget a -> IR.Gadget b) -> I.Control formMsg appMsg a -> I.Control formMsg appMsg b
mapGadget f (I.Control ( gadget, overrides )) =
    I.Control ( f gadget, overrides )


toGadget : Control formMsg appMsg output -> G.Gadget output
toGadget (I.Control ( gadget, _ )) =
    gadget


unit : Control formMsg appMsg ()
unit =
    fromGadget G.unit


bool : Control formMsg appMsg Bool
bool =
    fromGadget G.bool


int : Control formMsg appMsg Int
int =
    fromGadget G.int


float : Control formMsg appMsg Float
float =
    fromGadget G.float


char : Control formMsg appMsg Char
char =
    fromGadget G.char


string : Control formMsg appMsg String
string =
    fromGadget G.string


pair :
    Control formMsg appMsg a
    -> Control formMsg appMsg b
    -> Control formMsg appMsg ( a, b )
pair (I.Control ( a, aOverrides )) (I.Control ( b, bOverrides )) =
    I.Control
        ( G.pair a b
        , Dict.Extra.mapKeys (\path -> path ++ [ "0" ]) aOverrides
            |> Dict.union (Dict.Extra.mapKeys (\path -> path ++ [ "1" ]) bOverrides)
        )


triple :
    Control formMsg appMsg a
    -> Control formMsg appMsg b
    -> Control formMsg appMsg c
    -> Control formMsg appMsg ( a, b, c )
triple (I.Control ( a, aOverrides )) (I.Control ( b, bOverrides )) (I.Control ( c, cOverrides )) =
    I.Control
        ( G.triple a b c
        , Dict.Extra.mapKeys (\path -> path ++ [ "0" ]) aOverrides
            |> Dict.union (Dict.Extra.mapKeys (\path -> path ++ [ "1" ]) bOverrides)
            |> Dict.union (Dict.Extra.mapKeys (\path -> path ++ [ "2" ]) cOverrides)
        )


record : output -> RecordBuilder input output formMsg appMsg
record output =
    RecordBuilder ( G.record output, Dict.empty )


field :
    String
    -> (input -> field)
    -> Control formMsg appMsg field
    -> RecordBuilder input (field -> output) formMsg appMsg
    -> RecordBuilder input output formMsg appMsg
field name getter (I.Control ( g, thisOverrides )) (RecordBuilder ( builder, prevOverrides )) =
    RecordBuilder
        ( G.field name getter g builder
        , Dict.union
            (Dict.Extra.mapKeys (\path -> path ++ [ name ]) thisOverrides)
            prevOverrides
        )


endRecord :
    RecordBuilder output output formMsg appMsg
    -> Control formMsg appMsg output
endRecord (RecordBuilder ( builder, overrides )) =
    I.Control ( G.endRecord builder, overrides )


custom : input -> CustomBuilder input Never output formMsg appMsg
custom match =
    CustomBuilder ( G.custom match, Dict.empty )


variant0 :
    String
    -> output
    -> CustomBuilder (IR.Value -> input) hasAtLeastOneVariant output formMsg appMsg
    -> CustomBuilder input () output formMsg appMsg
variant0 name output (CustomBuilder ( builder, prevOverrides )) =
    CustomBuilder
        ( G.variant0 name output builder
        , prevOverrides
        )


variant1 :
    String
    -> (output -> a)
    -> Control formMsg appMsg output
    -> CustomBuilder ((output -> IR.Value) -> input) hasAtLeastOneVariant a formMsg appMsg
    -> CustomBuilder input () a formMsg appMsg
variant1 name ctor (I.Control ( gadget, overrides1 )) (CustomBuilder ( builder, prevOverrides )) =
    CustomBuilder
        ( G.variant1 name ctor gadget builder
        , prevOverrides
            |> Dict.union (Dict.Extra.mapKeys (\path -> path ++ [ "0", name ]) overrides1)
        )


variant2 :
    String
    -> (output -> a -> b)
    -> Control formMsg appMsg output
    -> Control formMsg appMsg a
    -> CustomBuilder ((output -> a -> IR.Value) -> input) hasAtLeastOneVariant b formMsg appMsg
    -> CustomBuilder input () b formMsg appMsg
variant2 name ctor (I.Control ( gadget1, overrides1 )) (I.Control ( gadget2, overrides2 )) (CustomBuilder ( builder, prevControls )) =
    CustomBuilder
        ( G.variant2 name ctor gadget1 gadget2 builder
        , prevControls
            |> Dict.union (Dict.Extra.mapKeys (\path -> path ++ [ "0", name ]) overrides1)
            |> Dict.union (Dict.Extra.mapKeys (\path -> path ++ [ "1", name ]) overrides2)
        )


endCustom :
    CustomBuilder (output -> IR.Value) () output formMsg appMsg
    -> Control formMsg appMsg output
endCustom (CustomBuilder ( builder, overrides )) =
    I.Control ( G.endCustom builder, overrides )


advanced :
    { modelGadget : G.Gadget model
    , msgGadget : G.Gadget controlMsg
    , outputGadget : G.Gadget output
    , init : ( model, Cmd (C.Send controlMsg formMsg appMsg) )
    , load : output -> ( model, Cmd (C.Send controlMsg formMsg appMsg) )
    , update : controlMsg -> model -> ( model, Cmd (C.Send controlMsg formMsg appMsg) )
    , notify : formMsg -> model -> ( model, Cmd (C.Send controlMsg formMsg appMsg) )
    , view : String -> model -> H.Html (C.Send controlMsg formMsg appMsg)
    , subscriptions : model -> Sub (C.Send controlMsg formMsg appMsg)
    , submit : model -> Result String output
    }
    -> Control formMsg appMsg output
advanced args =
    let
        control =
            C.new args
    in
    I.Control
        ( args.outputGadget
        , Dict.singleton [] (eraseOutputType control)
        )


sandbox :
    { init : model
    , load : output -> model
    , update : controlMsg -> model -> model
    , view : String -> model -> H.Html controlMsg
    , submit : model -> Result String output
    , modelGadget : IR.Gadget model
    , msgGadget : IR.Gadget controlMsg
    , outputGadget : IR.Gadget output
    }
    -> Control formMsg appMsg output
sandbox args =
    let
        control =
            C.sandbox args
    in
    I.Control
        ( args.outputGadget
        , Dict.singleton [] (eraseOutputType control)
        )


element :
    { init : ( model, Cmd msg )
    , load : output -> ( model, Cmd msg )
    , update : msg -> model -> ( model, Cmd msg )
    , view : String -> model -> H.Html msg
    , subscriptions : model -> Sub msg
    , submit : model -> Result String output
    , modelGadget : G.Gadget model
    , msgGadget : G.Gadget msg
    , outputGadget : G.Gadget output
    }
    -> Control formMsg appMsg output
element args =
    let
        control =
            C.element args
    in
    I.Control
        ( args.outputGadget
        , Dict.singleton [] (eraseOutputType control)
        )


label : String -> Control formMsg appMsg output -> Control formMsg appMsg output
label l (I.Control ( g, cs )) =
    I.Control ( g |> F.label l, cs )


customLabels : String -> List String -> Control formMsg appMsg output -> Control formMsg appMsg output
customLabels typeLabel variantLabels (I.Control ( g, cs )) =
    I.Control ( g |> F.customLabels typeLabel variantLabels, cs )


eraseOutputType : I.InternalControl formMsg appMsg output -> I.InternalControl formMsg appMsg Never
eraseOutputType (I.InternalControl c) =
    I.InternalControl c

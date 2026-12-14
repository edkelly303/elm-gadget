module Gadget.Adapter.Form.Internal.Form exposing
    ( Form
    , FormFunctions
    , Model
    , Msg
    , State
    , customLabels
    , end
    , label
    , new
    , registerControl
    , withControlView
    , withFeedbackView
    , withTopLevelView
    )

import Dict
import Gadget
import Gadget.Adapter.Form.Internal.Control as Control
import Gadget.Adapter.Form.Internal.Types as Internal exposing (Config, InternalControl(..), InternalControlData, Msg(..), Path, Router(..))
import Gadget.IR as IR exposing (Error, Type(..), Value(..), VariantType(..), VariantValue(..))
import Html as H
import Html.Attributes as HA
import Html.Events as HE
import List.Extra
import Result.Extra



{-
   d888888b db    db d8888b. d88888b .d8888.
   `~~88~~' `8b  d8' 88  `8D 88'     88'  YP
      88     `8bd8'  88oodD' 88ooooo `8bo.
      88       88    88~~~   88~~~~~   `Y8b.
      88       88    88      88.     db   8D
      YP       YP    88      Y88888P `8888Y'


-}


type alias FormFunctions formMsg appMsg output =
    { init : ( Model output, Cmd appMsg )
    , load : output -> Result (List Error) ( Model output, Cmd appMsg )
    , update : Msg formMsg -> Model output -> ( Model output, Cmd appMsg )
    , notify : formMsg -> Model output -> ( Model output, Cmd appMsg )
    , view : Model output -> H.Html appMsg
    , subscriptions : Model output -> Sub appMsg
    , submit : Model output -> Result (List Error) output
    }


type alias Msg formMsg =
    Internal.Msg formMsg


type Model output
    = Model { state : State, result : Result (List Error) output }


type State
    = Sum Int (List (List State))
    | Collection (List State)
    | Record Int (List State)
    | Pair State State
    | Triple State State State
    | Unit
    | Primitive Primitive Value


type Primitive
    = StringPrimitive
    | CharPrimitive
    | IntPrimitive
    | FloatPrimitive
    | BoolPrimitive
    | OtherPrimitive


type Form formMsg appMsg output
    = Form (Internal.Config formMsg appMsg output)


tools : IR.MetadataTools meta a
tools =
    IR.makeMetadataTools "Gadget.Adapter.Form"


label : String -> IR.Gadget a -> IR.Gadget a
label labelText gadget =
    tools.attach "label" Gadget.string labelText gadget


customLabels : String -> List String -> IR.Gadget a -> IR.Gadget a
customLabels typeLabel variantLabels gadget =
    gadget
        |> label typeLabel
        |> tools.attach "customLabels"
            (Gadget.list Gadget.string)
            variantLabels



{-
   d88888b  .d88b.  d8888b. .88b  d88. .d8888.
   88'     .8P  Y8. 88  `8D 88'YbdP`88 88'  YP
   88ooo   88    88 88oobY' 88  88  88 `8bo.
   88~~~   88    88 88`8b   88  88  88   `Y8b.
   88      `8b  d8' 88 `88. 88  88  88 db   8D
   YP       `Y88P'  88   YD YP  YP  YP `8888Y'


-}


new : (Msg formMsg -> appMsg) -> IR.Gadget output -> Form formMsg appMsg output
new msgToAppMsg outputGadget =
    let
        unwrap (InternalControl c) =
            c
    in
    Form
        { bool = unwrap Control.bool
        , int = unwrap Control.int
        , float = unwrap Control.float
        , char = unwrap Control.char
        , string = unwrap Control.string
        , viewFeedback = \error -> H.span [] [ H.text error ]
        , viewTopLevel = \{ fieldViews } -> fieldViews
        , viewControl =
            \validity inner ->
                [ H.div
                    [ HA.class "form-control"
                    , HA.class
                        (if validity then
                            "valid"

                         else
                            "invalid"
                        )
                    ]
                    inner
                ]
        , overrides = Dict.empty
        , outputGadget = outputGadget
        , msgToAppMsg = msgToAppMsg
        }


end :
    Form formMsg appMsg output
    -> FormFunctions formMsg appMsg output
end (Form config) =
    let
        outputType =
            IR.irType config.outputGadget

        init_ =
            let
                ( initialState, cmd ) =
                    init config rootPath outputType
            in
            ( Model
                { state = initialState
                , result = recalculate config initialState
                }
            , cmd
            )

        update_ msg (Model { state }) =
            let
                ( updatedState, cmd ) =
                    update config rootPath outputType msg state
            in
            ( Model
                { state = updatedState
                , result = recalculate config updatedState
                }
            , cmd
            )

        load_ output =
            output
                |> IR.fromInput config.outputGadget
                |> load config rootPath outputType
                |> Result.map
                    (\( loadedState, loadedCmd ) ->
                        ( Model
                            { state = loadedState
                            , result = recalculate config loadedState
                            }
                        , loadedCmd
                        )
                    )

        notify_ formMsg model =
            update_ (FormMsg formMsg) model

        view_ (Model { state, result }) =
            view config rootPath result outputType state
                |> H.form []

        subscriptions_ (Model { state }) =
            subscriptions config rootPath outputType state

        submit_ (Model { result }) =
            result
    in
    { init = init_
    , load = load_
    , update = update_
    , notify = notify_
    , view = view_
    , subscriptions = subscriptions_
    , submit = submit_
    }


registerControl :
    Path
    -> InternalControl formMsg appMsg controlOutput
    -> Form formMsg appMsg output
    -> Form formMsg appMsg output
registerControl path controlBuilder (Form builder) =
    let
        (InternalControl internalControl) =
            controlBuilder
    in
    Form { builder | overrides = Dict.insert path internalControl builder.overrides }


withControlView :
    (Bool -> List (H.Html appMsg) -> List (H.Html appMsg))
    -> Form formMsg appMsg output
    -> Form formMsg appMsg output
withControlView f (Form builder) =
    Form { builder | viewControl = f }


withFeedbackView :
    (String -> H.Html appMsg)
    -> Form formMsg appMsg output
    -> Form formMsg appMsg output
withFeedbackView f (Form builder) =
    Form { builder | viewFeedback = f }


withTopLevelView :
    ({ switchActiveField : Int -> appMsg
     , activeField : Int
     , fieldViews : List (H.Html appMsg)
     , result : Result (Dict.Dict Path (List String)) output
     }
     -> List (H.Html appMsg)
    )
    -> Form formMsg appMsg output
    -> Form formMsg appMsg output
withTopLevelView f (Form builder) =
    Form { builder | viewTopLevel = f }



{-
   d888888b d8b   db d888888b d888888b
     `88'   888o  88   `88'   `~~88~~'
      88    88V8o 88    88       88
      88    88 V8o88    88       88
     .88.   88  V888   .88.      88
   Y888888P VP   V8P Y888888P    YP


-}


init :
    Config formMsg appMsg output
    -> Path
    -> Type
    -> ( State, Cmd appMsg )
init config path type_ =
    let
        makePrimitive primitive control =
            let
                ( mdl, cmd ) =
                    control.init
            in
            ( Primitive primitive mdl
            , Cmd.map (msgMapper config path) cmd
            )
    in
    case Dict.get path config.overrides of
        Just control ->
            makePrimitive OtherPrimitive control

        Nothing ->
            case type_ of
                UnitType _ ->
                    ( Unit, Cmd.none )

                IntType _ ->
                    makePrimitive IntPrimitive config.int

                FloatType _ ->
                    makePrimitive FloatPrimitive config.float

                StringType _ ->
                    makePrimitive StringPrimitive config.string

                CharType _ ->
                    makePrimitive CharPrimitive config.char

                BoolType _ ->
                    makePrimitive BoolPrimitive config.bool

                PairType _ aType bType ->
                    let
                        ( aValue, aCmd ) =
                            init config ("0" :: path) aType

                        ( bValue, bCmd ) =
                            init config ("1" :: path) bType
                    in
                    ( Pair aValue bValue
                    , Cmd.batch [ aCmd, bCmd ]
                    )

                TripleType _ aType bType cType ->
                    let
                        ( aValue, aCmd ) =
                            init config ("0" :: path) aType

                        ( bValue, bCmd ) =
                            init config ("1" :: path) bType

                        ( cValue, cCmd ) =
                            init config ("2" :: path) cType
                    in
                    ( Triple aValue bValue cValue
                    , Cmd.batch [ aCmd, bCmd, cCmd ]
                    )

                ListType _ _ ->
                    ( Collection [], Cmd.none )

                RecordType _ namedFieldTypes ->
                    let
                        ( fieldStates, cmds ) =
                            List.foldr
                                (\( thisFieldName, thisFieldType ) ( prevFieldStates, prevCmds ) ->
                                    let
                                        ( thisFieldState, cmd ) =
                                            init config (thisFieldName :: path) thisFieldType
                                    in
                                    ( thisFieldState :: prevFieldStates
                                    , cmd :: prevCmds
                                    )
                                )
                                ( [], [] )
                                namedFieldTypes
                    in
                    ( Record 0 fieldStates
                    , Cmd.batch cmds
                    )

                CustomType _ firstNamedVariantType restNamedVariantTypes ->
                    let
                        namedVariantTypes =
                            firstNamedVariantType :: restNamedVariantTypes

                        ( variantStates, cmds ) =
                            List.foldr
                                (\( thisVariantName, thisVariantType ) ( prevVariantStates, prevVariantCmds ) ->
                                    let
                                        thisVariantArgTypes =
                                            variantTypeToArgsList thisVariantType

                                        ( thisVariantState, thisVariantCmds ) =
                                            List.Extra.indexedFoldl
                                                (\idx argType ( prevArgStates, prevArgCmds ) ->
                                                    let
                                                        ( argState, argCmd ) =
                                                            init config (String.fromInt idx :: thisVariantName :: path) argType
                                                    in
                                                    ( argState :: prevArgStates
                                                    , argCmd :: prevArgCmds
                                                    )
                                                )
                                                ( [], [] )
                                                thisVariantArgTypes
                                    in
                                    ( List.reverse thisVariantState :: prevVariantStates
                                    , thisVariantCmds ++ prevVariantCmds
                                    )
                                )
                                ( [], [] )
                                namedVariantTypes
                    in
                    ( Sum 0 variantStates
                    , Cmd.batch cmds
                    )

                LazyType _ thunk ->
                    init config path (thunk ())



{-
   db       .d88b.   .d8b.  d8888b.
   88      .8P  Y8. d8' `8b 88  `8D
   88      88    88 88ooo88 88   88
   88      88    88 88~~~88 88   88
   88booo. `8b  d8' 88   88 88  .8D
   Y88888P  `Y88P'  YP   YP Y8888D'


-}


load :
    Config formMsg appMsg output
    -> Path
    -> Type
    -> Value
    -> Result (List Error) ( State, Cmd appMsg )
load config path type_ value =
    let
        loadPrimitive primitive control =
            control.load value
                |> Result.map
                    (\( mdl, cmd ) ->
                        ( Primitive primitive mdl
                        , Cmd.map (msgMapper config path) cmd
                        )
                    )
    in
    case Dict.get path config.overrides of
        Just control ->
            loadPrimitive OtherPrimitive control

        Nothing ->
            case ( value, type_ ) of
                ( UnitValue, UnitType _ ) ->
                    Ok ( Unit, Cmd.none )

                ( IntValue _, IntType _ ) ->
                    loadPrimitive IntPrimitive config.int

                ( FloatValue _, FloatType _ ) ->
                    loadPrimitive FloatPrimitive config.float

                ( StringValue _, StringType _ ) ->
                    loadPrimitive StringPrimitive config.string

                ( CharValue _, CharType _ ) ->
                    loadPrimitive CharPrimitive config.char

                ( BoolValue _, BoolType _ ) ->
                    loadPrimitive BoolPrimitive config.bool

                ( PairValue aValue bValue, PairType _ aType bType ) ->
                    Result.map2
                        (\( aState, aCmd ) ( bState, bCmd ) ->
                            ( Pair aState bState
                            , Cmd.batch [ aCmd, bCmd ]
                            )
                        )
                        (load config ("0" :: path) aType aValue)
                        (load config ("1" :: path) bType bValue)

                ( TripleValue aValue bValue cValue, TripleType _ aType bType cType ) ->
                    Result.map3
                        (\( aState, aCmd ) ( bState, bCmd ) ( cState, cCmd ) ->
                            ( Triple aState bState cState
                            , Cmd.batch [ aCmd, bCmd, cCmd ]
                            )
                        )
                        (load config ("0" :: path) aType aValue)
                        (load config ("1" :: path) bType bValue)
                        (load config ("2" :: path) cType cValue)

                ( ListValue itemValues, ListType _ itemType ) ->
                    itemValues
                        |> List.indexedMap
                            (\idx itemValue ->
                                load config (String.fromInt idx :: path) itemType itemValue
                            )
                        |> Result.Extra.combine
                        |> Result.map
                            (\itemStatesAndCmds ->
                                List.unzip itemStatesAndCmds
                                    |> Tuple.mapBoth Collection Cmd.batch
                            )

                ( RecordValue fieldValues, RecordType _ fieldTypes ) ->
                    let
                        fieldStatesAndCmdsResults =
                            List.foldl
                                (\( ( _, thisFieldValue ), ( thisFieldName, thisFieldType ) ) prevFieldStates ->
                                    load config (thisFieldName :: path) thisFieldType thisFieldValue :: prevFieldStates
                                )
                                []
                                (List.Extra.zip fieldValues fieldTypes)
                    in
                    fieldStatesAndCmdsResults
                        |> List.reverse
                        |> Result.Extra.combine
                        |> Result.map
                            (\fieldStatesAndCmds ->
                                List.unzip fieldStatesAndCmds
                                    |> Tuple.mapBoth (Record 0) Cmd.batch
                            )

                ( CustomValue selected ( _, thisVariantValue ), CustomType _ firstNamedVariantType restNamedVariantTypes ) ->
                    let
                        namedVariantTypes =
                            firstNamedVariantType :: restNamedVariantTypes

                        variantStateAndCmdResults =
                            List.Extra.indexedFoldl
                                (\variantIdx ( thisVariantName, thisVariantType ) prevVariantResult ->
                                    let
                                        thisVariantArgTypes =
                                            variantTypeToArgsList thisVariantType

                                        argPath argIdx =
                                            String.fromInt argIdx :: thisVariantName :: path

                                        thisVariantResult =
                                            if variantIdx == selected then
                                                let
                                                    thisVariantArgTypesAndValues =
                                                        List.Extra.zip
                                                            thisVariantArgTypes
                                                            (variantValueToArgsList thisVariantValue)
                                                in
                                                List.Extra.indexedFoldl
                                                    (\argIdx ( argType, argValue ) prevResult ->
                                                        Result.map2
                                                            (\prev ( argState, argCmd ) ->
                                                                { argStates = argState :: prev.argStates
                                                                , argCmds = argCmd :: prev.argCmds
                                                                }
                                                            )
                                                            prevResult
                                                            (load config (argPath argIdx) argType argValue)
                                                    )
                                                    (Ok { argStates = [], argCmds = [] })
                                                    thisVariantArgTypesAndValues

                                            else
                                                List.Extra.indexedFoldl
                                                    (\argIdx argType prevResult ->
                                                        Result.map2
                                                            (\prev ( argState, argCmd ) ->
                                                                { argStates = argState :: prev.argStates
                                                                , argCmds = argCmd :: prev.argCmds
                                                                }
                                                            )
                                                            prevResult
                                                            (init config (argPath argIdx) argType |> Ok)
                                                    )
                                                    (Ok { argStates = [], argCmds = [] })
                                                    thisVariantArgTypes
                                    in
                                    case ( thisVariantResult, prevVariantResult ) of
                                        ( Ok thisVariant, Ok prevVariant ) ->
                                            Ok
                                                { variantStates = List.reverse thisVariant.argStates :: prevVariant.variantStates
                                                , variantCmds = []
                                                }

                                        ( Err e, _ ) ->
                                            Err e

                                        ( _, Err e ) ->
                                            Err e
                                )
                                (Ok { variantStates = [], variantCmds = [] })
                                namedVariantTypes
                    in
                    variantStateAndCmdResults
                        |> Result.map
                            (\{ variantStates, variantCmds } ->
                                ( Sum selected (List.reverse variantStates)
                                , Cmd.batch variantCmds
                                )
                            )

                _ ->
                    Err [ { path = path, error = "Fatal error in `load` function" } ]



{-
   db    db d8888b. d8888b.  .d8b.  d888888b d88888b
   88    88 88  `8D 88  `8D d8' `8b `~~88~~' 88'
   88    88 88oodD' 88   88 88ooo88    88    88ooooo
   88    88 88~~~   88   88 88~~~88    88    88~~~~~
   88b  d88 88      88  .8D 88   88    88    88.
   ~Y8888P' 88      Y8888D' YP   YP    YP    Y88888P


-}


update :
    Config formMsg appMsg output
    -> Path
    -> Type
    -> Msg formMsg
    -> State
    -> ( State, Cmd appMsg )
update config statePath type_ msg state =
    case ( state, type_ ) of
        ( Unit, _ ) ->
            ( Unit, Cmd.none )

        ( Primitive primitive controlState, _ ) ->
            case lookupControl primitive statePath config of
                Just control ->
                    case msg of
                        FormMsg formMsg ->
                            let
                                ( newControlState, controlCmd ) =
                                    control.notify formMsg controlState
                            in
                            ( Primitive primitive newControlState
                            , Cmd.map (msgMapper config statePath) controlCmd
                            )

                        ControlMsg msgPath controlMsg ->
                            if msgPath == statePath then
                                let
                                    ( newControlState, controlCmd ) =
                                        control.update controlMsg controlState
                                in
                                ( Primitive primitive newControlState
                                , Cmd.map (msgMapper config statePath) controlCmd
                                )

                            else
                                ( state, Cmd.none )

                Nothing ->
                    ( state, Cmd.none )

        ( Pair aState bState, PairType _ aType bType ) ->
            let
                ( newAState, aCmd ) =
                    update config ("0" :: statePath) aType msg aState

                ( newBState, bCmd ) =
                    update config ("1" :: statePath) bType msg bState
            in
            ( Pair newAState newBState
            , Cmd.batch [ aCmd, bCmd ]
            )

        ( Triple aState bState cState, TripleType _ aType bType cType ) ->
            let
                ( newAState, aCmd ) =
                    update config ("0" :: statePath) aType msg aState

                ( newBState, bCmd ) =
                    update config ("1" :: statePath) bType msg bState

                ( newCState, cCmd ) =
                    update config ("2" :: statePath) cType msg cState
            in
            ( Triple newAState newBState newCState
            , Cmd.batch [ aCmd, bCmd, cCmd ]
            )

        ( Collection itemStates, ListType _ itemType ) ->
            let
                ( newItemStates, cmds ) =
                    List.indexedMap
                        (\idx itemState ->
                            update config (String.fromInt idx :: statePath) itemType msg itemState
                        )
                        itemStates
                        |> List.unzip
            in
            ( Collection newItemStates, Cmd.batch cmds )

        ( Record selected fieldStates, RecordType _ fieldTypes ) ->
            let
                continue () =
                    let
                        ( newFields, cmds ) =
                            List.Extra.zip fieldTypes fieldStates
                                |> List.foldr
                                    (\( ( fieldName, fieldType ), fieldState ) ( prevFields, prevCmds ) ->
                                        let
                                            ( newFieldState, fieldCmd ) =
                                                update config (fieldName :: statePath) fieldType msg fieldState
                                        in
                                        ( newFieldState :: prevFields
                                        , fieldCmd :: prevCmds
                                        )
                                    )
                                    ( [], [] )
                    in
                    ( Record selected newFields
                    , Cmd.batch cmds
                    )
            in
            case msg of
                ControlMsg msgPath msgValue ->
                    if msgPath == statePath then
                        let
                            newSelected =
                                msgValue
                                    |> IR.toOutput Gadget.int
                                    |> Result.withDefault selected
                        in
                        ( Record newSelected fieldStates, Cmd.none )

                    else
                        continue ()

                FormMsg _ ->
                    continue ()

        ( Sum selected variantStates, CustomType _ firstNamedVariantType restNamedVariantTypes ) ->
            let
                continue () =
                    let
                        variantStatesAndNamedTypes =
                            List.Extra.zip
                                variantStates
                                (firstNamedVariantType :: restNamedVariantTypes)

                        ( newVariantStates, variantCmds ) =
                            List.foldl
                                (\( thisVariantState, ( thisVariantName, thisVariantType ) ) ( prevVariantStates, prevVariantCmds ) ->
                                    let
                                        thisVariantArgTypesAndValues =
                                            List.Extra.zip
                                                (variantTypeToArgsList thisVariantType)
                                                thisVariantState

                                        ( newThisVariantState, thisVariantCmds ) =
                                            List.Extra.indexedFoldl
                                                (\argIdx ( argType, argState ) ( prevArgStates, prevArgCmds ) ->
                                                    let
                                                        argPath =
                                                            String.fromInt argIdx :: thisVariantName :: statePath

                                                        ( newArgState, newArgCmd ) =
                                                            update config argPath argType msg argState
                                                    in
                                                    ( newArgState :: prevArgStates
                                                    , newArgCmd :: prevArgCmds
                                                    )
                                                )
                                                ( [], [] )
                                                thisVariantArgTypesAndValues
                                    in
                                    ( List.reverse newThisVariantState :: prevVariantStates
                                    , thisVariantCmds ++ prevVariantCmds
                                    )
                                )
                                ( [], [] )
                                variantStatesAndNamedTypes
                    in
                    ( Sum selected (List.reverse newVariantStates)
                    , Cmd.batch variantCmds
                    )
            in
            case msg of
                ControlMsg msgPath msgValue ->
                    if msgPath == statePath then
                        case IR.toOutput Gadget.int msgValue of
                            Ok newSelected ->
                                ( Sum newSelected variantStates, Cmd.none )

                            Err _ ->
                                ( Sum selected variantStates, Cmd.none )

                    else
                        continue ()

                FormMsg _ ->
                    continue ()

        _ ->
            ( Unit, Cmd.none )


lookupControl : Primitive -> Path -> Config formMsg appMsg output -> Maybe (InternalControlData formMsg appMsg)
lookupControl primitive path config =
    case primitive of
        IntPrimitive ->
            Just config.int

        StringPrimitive ->
            Just config.string

        CharPrimitive ->
            Just config.char

        FloatPrimitive ->
            Just config.float

        BoolPrimitive ->
            Just config.bool

        OtherPrimitive ->
            Dict.get path config.overrides



{-
   db    db d888888b d88888b db   d8b   db
   88    88   `88'   88'     88   I8I   88
   Y8    8P    88    88ooooo 88   I8I   88
   `8b  d8'    88    88~~~~~ Y8   I8I   88
    `8bd8'    .88.   88.     `8b d8'8b d8'
      YP    Y888888P Y88888P  `8b8' `8d8'


-}


view :
    Config formMsg appMsg output
    -> Path
    -> Result (List Error) output
    -> Type
    -> State
    -> List (H.Html appMsg)
view config path result type_ state =
    let
        errors =
            Result.mapError
                (\errs ->
                    errs
                        |> List.Extra.gatherEqualsBy .path
                        |> List.map (\( e, es ) -> ( e.path, e.error :: List.map .error es ))
                        |> Dict.fromList
                )
                result
    in
    viewHelp config errors path type_ state


viewHelp :
    Config formMsg appMsg output
    -> Result (Dict.Dict Path (List String)) output
    -> Path
    -> Type
    -> State
    -> List (H.Html appMsg)
viewHelp config result path type_ state =
    let
        id =
            pathToString path

        maybeLabel =
            tools.extract type_
                |> tools.decode "label" Gadget.string

        optionalLabel =
            case maybeLabel of
                Nothing ->
                    H.text ""

                Just l ->
                    H.label [ HA.for id ] [ H.text l ]

        requiredLabel =
            H.label [ HA.for id ] [ H.text (Maybe.withDefault id maybeLabel) ]
    in
    case ( state, type_ ) of
        ( Unit, _ ) ->
            []

        ( Primitive primitive primitiveState, _ ) ->
            case lookupControl primitive path config of
                Just control ->
                    config.viewControl False
                        [ requiredLabel
                        , control.view id primitiveState
                            |> H.map (msgMapper config path)
                        , H.div []
                            (case Result.mapError (Dict.get path) result of
                                Err (Just errorStrings) ->
                                    List.map config.viewFeedback errorStrings

                                Err Nothing ->
                                    []

                                Ok _ ->
                                    []
                            )
                        ]

                Nothing ->
                    [ H.text "view error: control not found" ]

        ( Record selected fieldStates, RecordType _ fieldTypes ) ->
            let
                fieldViews =
                    List.Extra.zip fieldTypes fieldStates
                        |> List.concatMap
                            (\( ( fieldName, fieldType ), fieldState ) ->
                                viewHelp config result (fieldName :: path) fieldType fieldState
                            )
            in
            -- optionalLabel :: fields
            optionalLabel
                :: (if path == rootPath then
                        config.viewTopLevel
                            { result = result
                            , fieldViews = fieldViews
                            , activeField = selected
                            , switchActiveField = \newSelected -> msgMapper config path (RouteToSelf (IR.fromInput Gadget.int newSelected))
                            }

                    else
                        fieldViews
                   )

        ( Collection itemStates, ListType _ itemType ) ->
            requiredLabel
                :: List.concat
                    (List.indexedMap
                        (\idx itemState ->
                            viewHelp config result (String.fromInt idx :: path) itemType itemState
                        )
                        itemStates
                    )

        ( Pair aState bState, PairType _ aType bType ) ->
            optionalLabel
                :: List.concat
                    [ viewHelp config result ("0" :: path) aType aState
                    , viewHelp config result ("1" :: path) bType bState
                    ]

        ( Triple aState bState cState, TripleType _ aType bType cType ) ->
            optionalLabel
                :: List.concat
                    [ viewHelp config result ("0" :: path) aType aState
                    , viewHelp config result ("1" :: path) bType bState
                    , viewHelp config result ("2" :: path) cType cState
                    ]

        ( Sum selected variantStates, CustomType _ firstNamedVariantType restNamedVariantTypes ) ->
            let
                namedVariantTypesAndStates =
                    List.Extra.zip
                        (firstNamedVariantType :: restNamedVariantTypes)
                        variantStates
            in
            case List.Extra.getAt selected namedVariantTypesAndStates of
                Just ( ( variantName, variantType ), argStates ) ->
                    let
                        argTypes =
                            variantTypeToArgsList variantType

                        argTypesAndStates =
                            List.Extra.zip argTypes argStates

                        args =
                            List.indexedMap
                                (\idx ( argType, argState ) ->
                                    viewHelp config result (String.fromInt idx :: variantName :: path) argType argState
                                )
                                argTypesAndStates
                                |> List.concat

                        selector =
                            H.fieldset []
                                (List.indexedMap
                                    (\idx ( ( thisVariantName, _ ), _ ) ->
                                        let
                                            radioId =
                                                (String.fromInt idx :: path)
                                                    |> pathToString
                                        in
                                        H.span [ HA.class "radio-item" ]
                                            [ H.input
                                                [ HA.type_ "radio"
                                                , HA.checked (idx == selected)
                                                , HE.onCheck (\_ -> RouteToSelf (IR.fromInput Gadget.int idx))
                                                , HA.id radioId
                                                , HA.name (pathToString path)
                                                ]
                                                []
                                            , H.label [ HA.for radioId ] [ H.text thisVariantName ]
                                            ]
                                    )
                                    namedVariantTypesAndStates
                                )
                                |> H.map (msgMapper config path)
                    in
                    config.viewControl False [ optionalLabel, selector ] ++ args

                Nothing ->
                    [ H.text "uh oh! invalid variant selection in view function" ]

        _ ->
            [ H.text "uh oh! type mismatch in view function" ]



{-
   .d8888. db    db d8888b. .d8888.
   88'  YP 88    88 88  `8D 88'  YP
   `8bo.   88    88 88oooY' `8bo.
     `Y8b. 88    88 88~~~b.   `Y8b.
   db   8D 88b  d88 88   8D db   8D
   `8888Y' ~Y8888P' Y8888P' `8888Y'


-}


subscriptions : Config formMsg appMsg output -> Path -> Type -> State -> Sub appMsg
subscriptions config path type_ state =
    case ( state, type_ ) of
        ( Unit, _ ) ->
            Sub.none

        ( Primitive primitive stateValue, _ ) ->
            case lookupControl primitive path config of
                Just control ->
                    control.subscriptions stateValue
                        |> Sub.map (msgMapper config path)

                Nothing ->
                    Sub.none

        ( Pair a b, PairType _ aType bType ) ->
            Sub.batch
                [ subscriptions config ("0" :: path) aType a
                , subscriptions config ("1" :: path) bType b
                ]

        ( Triple a b c, TripleType _ aType bType cType ) ->
            Sub.batch
                [ subscriptions config ("0" :: path) aType a
                , subscriptions config ("1" :: path) bType b
                , subscriptions config ("2" :: path) cType c
                ]

        ( Record _ fieldStates, RecordType _ fieldTypes ) ->
            List.Extra.zip fieldStates fieldTypes
                |> List.map
                    (\( fieldState, ( fieldName, fieldType ) ) ->
                        subscriptions config (fieldName :: path) fieldType fieldState
                    )
                |> Sub.batch

        ( Collection itemStates, ListType _ itemType ) ->
            itemStates
                |> List.indexedMap (\idx itemState -> subscriptions config (String.fromInt idx :: path) itemType itemState)
                |> Sub.batch

        ( Sum _ variantStates, CustomType _ firstNamedVariantType restNamedVariantTypes ) ->
            List.Extra.zip variantStates (firstNamedVariantType :: restNamedVariantTypes)
                |> List.concatMap
                    (\( argStates, ( variantName, variantType ) ) ->
                        argStates
                            |> List.Extra.zip (variantTypeToArgsList variantType)
                            |> List.indexedMap
                                (\idx ( argType, argState ) ->
                                    subscriptions config (String.fromInt idx :: variantName :: path) argType argState
                                )
                    )
                |> Sub.batch

        _ ->
            Sub.none



{-
   .d8888. db    db d8888b. .88b  d88. d888888b d888888b
   88'  YP 88    88 88  `8D 88'YbdP`88   `88'   `~~88~~'
   `8bo.   88    88 88oooY' 88  88  88    88       88
     `Y8b. 88    88 88~~~b. 88  88  88    88       88
   db   8D 88b  d88 88   8D 88  88  88   .88.      88
   `8888Y' ~Y8888P' Y8888P' YP  YP  YP Y888888P    YP


-}


recalculate : Config formMsg msg output -> State -> Result (List Error) output
recalculate config state =
    let
        ( parsedValue, parsingErrors ) =
            recalculateHelp config rootPath (IR.irType config.outputGadget) state
    in
    case ( parsingErrors, IR.toOutput config.outputGadget parsedValue ) of
        ( [], Ok output ) ->
            Ok output

        ( _, Ok _ ) ->
            Err parsingErrors

        ( [], Err validationErrors ) ->
            Err validationErrors

        ( _, Err validationErrors ) ->
            let
                parsingErrorPaths =
                    parsingErrors
                        |> List.map .path
                        |> List.Extra.unique

                filteredValidationErrors =
                    -- don't keep validation errors for paths that are
                    -- ancestors of parsing errors (because these
                    -- validation errors will potentially be based on
                    -- dummy values, so they should be discarded)
                    List.filter
                        (\validationError ->
                            parsingErrorPaths
                                |> List.any
                                    (\parsingErrorPath ->
                                        validationError.path |> pathIsAncestorOf parsingErrorPath
                                    )
                                |> not
                        )
                        validationErrors
            in
            Err (parsingErrors ++ filteredValidationErrors)


recalculateHelp : Config formMsg msg output -> Path -> Type -> State -> ( Value, List Error )
recalculateHelp config path type_ state =
    case ( state, type_ ) of
        ( Unit, _ ) ->
            ( UnitValue, [] )

        ( Primitive primitive stateValue, _ ) ->
            case lookupControl primitive path config of
                Just control ->
                    case control.submit path stateValue of
                        Ok value ->
                            ( value, [] )

                        Err errs ->
                            ( control.dummyOutputValue, errs )

                Nothing ->
                    ( UnitValue
                    , [ { path = path, error = "uh oh, control not found in submit" } ]
                    )

        ( Pair a b, PairType _ aType bType ) ->
            let
                ( aValue, aErrs ) =
                    recalculateHelp config ("0" :: path) aType a

                ( bValue, bErrs ) =
                    recalculateHelp config ("1" :: path) bType b
            in
            ( PairValue aValue bValue, aErrs ++ bErrs )

        ( Triple a b c, TripleType _ aType bType cType ) ->
            let
                ( aValue, aErrs ) =
                    recalculateHelp config ("0" :: path) aType a

                ( bValue, bErrs ) =
                    recalculateHelp config ("1" :: path) bType b

                ( cValue, cErrs ) =
                    recalculateHelp config ("2" :: path) cType c
            in
            ( TripleValue aValue bValue cValue, aErrs ++ bErrs ++ cErrs )

        ( Collection itemStates, ListType _ itemType ) ->
            let
                ( itemValues, errors ) =
                    List.indexedMap
                        (\idx itemState ->
                            recalculateHelp config (String.fromInt idx :: path) itemType itemState
                        )
                        itemStates
                        |> List.unzip
            in
            ( ListValue itemValues, List.concat errors )

        ( Record _ fieldStates, RecordType _ fieldTypes ) ->
            let
                ( namedValues, errors ) =
                    List.Extra.zip fieldStates fieldTypes
                        |> List.map
                            (\( fieldState, ( fieldName, fieldType ) ) ->
                                let
                                    ( value, errs ) =
                                        recalculateHelp config (fieldName :: path) fieldType fieldState
                                in
                                ( ( fieldName, value ), errs )
                            )
                        |> List.unzip
            in
            ( RecordValue namedValues, List.concat errors )

        ( Sum selected variantStates, CustomType _ firstNamedVariantType restNamedVariantTypes ) ->
            let
                maybe =
                    List.Extra.zip variantStates (firstNamedVariantType :: restNamedVariantTypes)
                        |> List.Extra.getAt selected
                        |> Maybe.map
                            (\( thisVariantState, ( thisVariantName, thisVariantType ) ) ->
                                let
                                    argStatesAndTypes =
                                        List.Extra.zip
                                            thisVariantState
                                            (variantTypeToArgsList thisVariantType)
                                in
                                List.indexedMap
                                    (\argIdx ( thisArgState, thisArgType ) ->
                                        recalculateHelp config (String.fromInt argIdx :: thisVariantName :: path) thisArgType thisArgState
                                    )
                                    argStatesAndTypes
                                    |> List.unzip
                                    |> Tuple.mapFirst
                                        (argsListToVariantValue
                                            -- pretty sure this can't fail
                                            >> Result.withDefault Variant0Value
                                        )
                                    |> Tuple.mapSecond List.concat
                                    |> (\( value, errs ) -> ( thisVariantName, value, errs ))
                            )
            in
            case maybe of
                Just ( variantName, variantValue, errors ) ->
                    ( CustomValue selected ( variantName, variantValue ), errors )

                Nothing ->
                    ( UnitValue, [ { path = path, error = "uh oh, variant not found at selected index in submit" } ] )

        _ ->
            ( UnitValue, [ { path = path, error = "uh oh, type/value mismatch in submit" } ] )


msgMapper : Config formMsg appMsg output -> Path -> Router Value formMsg appMsg -> appMsg
msgMapper config path msg =
    case msg of
        RouteToSelf toSelf ->
            config.msgToAppMsg (ControlMsg path toSelf)

        RouteToForm toAll ->
            config.msgToAppMsg (FormMsg toAll)

        RouteToApp toApp ->
            toApp



{-
   d8888b.  .d8b.  d888888b db   db
   88  `8D d8' `8b `~~88~~' 88   88
   88oodD' 88ooo88    88    88ooo88
   88~~~   88~~~88    88    88~~~88
   88      88   88    88    88   88
   88      YP   YP    YP    YP   YP


-}


rootPath : Path
rootPath =
    []


pathToString : Path -> String
pathToString path =
    List.reverse path
        |> String.join "-"


pathIsAncestorOf : Path -> Path -> Bool
pathIsAncestorOf descendant ancestor =
    pathIsAncestorOfHelp (List.reverse descendant) (List.reverse ancestor)


pathIsAncestorOfHelp : Path -> Path -> Bool
pathIsAncestorOfHelp descendant ancestor =
    case ( descendant, ancestor ) of
        ( [], [] ) ->
            True

        ( d :: restD, a :: restA ) ->
            if d == a then
                pathIsAncestorOfHelp restD restA

            else
                False

        ( [], _ :: _ ) ->
            -- descendant is shorter than ancestor, so it can't really be a descendant
            False

        ( _ :: _, [] ) ->
            True



{-
   db    db  .d8b.  d8888b. d888888b  .d8b.  d8b   db d888888b
   88    88 d8' `8b 88  `8D   `88'   d8' `8b 888o  88 `~~88~~'
   Y8    8P 88ooo88 88oobY'    88    88ooo88 88V8o 88    88
   `8b  d8' 88~~~88 88`8b      88    88~~~88 88 V8o88    88
    `8bd8'  88   88 88 `88.   .88.   88   88 88  V888    88
      YP    YP   YP 88   YD Y888888P YP   YP VP   V8P    YP



-}


argsListToVariantValue : List Value -> Result String IR.VariantValue
argsListToVariantValue l =
    case l of
        [] ->
            Ok IR.Variant0Value

        [ arg1 ] ->
            Ok <| IR.Variant1Value arg1

        [ arg1, arg2 ] ->
            Ok <| IR.Variant2Value arg1 arg2

        [ arg1, arg2, arg3 ] ->
            Ok <| IR.Variant3Value arg1 arg2 arg3

        [ arg1, arg2, arg3, arg4 ] ->
            Ok <| IR.Variant4Value arg1 arg2 arg3 arg4

        [ arg1, arg2, arg3, arg4, arg5 ] ->
            Ok <| IR.Variant5Value arg1 arg2 arg3 arg4 arg5

        _ ->
            Err "Variant has too many args"


variantTypeToArgsList : VariantType -> List Type
variantTypeToArgsList v =
    case v of
        Variant0Type ->
            []

        Variant1Type arg1 ->
            [ arg1 ]

        Variant2Type arg1 arg2 ->
            [ arg1, arg2 ]

        Variant3Type arg1 arg2 arg3 ->
            [ arg1, arg2, arg3 ]

        Variant4Type arg1 arg2 arg3 arg4 ->
            [ arg1, arg2, arg3, arg4 ]

        Variant5Type arg1 arg2 arg3 arg4 arg5 ->
            [ arg1, arg2, arg3, arg4, arg5 ]


variantValueToArgsList : VariantValue -> List Value
variantValueToArgsList v =
    case v of
        Variant0Value ->
            []

        Variant1Value arg1 ->
            [ arg1 ]

        Variant2Value arg1 arg2 ->
            [ arg1, arg2 ]

        Variant3Value arg1 arg2 arg3 ->
            [ arg1, arg2, arg3 ]

        Variant4Value arg1 arg2 arg3 arg4 ->
            [ arg1, arg2, arg3, arg4 ]

        Variant5Value arg1 arg2 arg3 arg4 arg5 ->
            [ arg1, arg2, arg3, arg4, arg5 ]

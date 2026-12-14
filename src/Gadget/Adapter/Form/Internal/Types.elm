module Gadget.Adapter.Form.Internal.Types exposing
    ( Config
    , Control(..)
    , InternalControl(..)
    , InternalControlData
    , Msg(..)
    , Overrides
    , Path
    , Router(..)
    , UI(..)
    )

import Dict exposing (Dict)
import Gadget.IR as IR exposing (Error, Value)
import Html as H


type Router controlMsg formMsg appMsg
    = RouteToSelf controlMsg
    | RouteToForm formMsg
    | RouteToApp appMsg


type Control formMsg appMsg output
    = Control ( IR.Gadget output, Overrides formMsg appMsg )


type alias Overrides formMsg appMsg =
    Dict Path (InternalControl formMsg appMsg Never)


type InternalControl formMsg appMsg output
    = InternalControl (InternalControlData formMsg appMsg)


type alias InternalControlData formMsg appMsg =
    { init : ( Value, Cmd (Router Value formMsg appMsg) )
    , load : Value -> Result (List Error) ( Value, Cmd (Router Value formMsg appMsg) )
    , dummyOutputValue : Value
    , update : Value -> Value -> ( Value, Cmd (Router Value formMsg appMsg) )
    , notify : formMsg -> Value -> ( Value, Cmd (Router Value formMsg appMsg) )
    , view : String -> Value -> H.Html (Router Value formMsg appMsg)
    , subscriptions : Value -> Sub (Router Value formMsg appMsg)
    , submit : Path -> Value -> Result (List Error) Value
    , layout : List UI
    }


type UI
    = Label
    | Input
    | Feedback


type alias Path =
    List String


type Msg formMsg
    = ControlMsg Path Value
    | FormMsg formMsg


type alias Config formMsg appMsg output =
    { bool : InternalControlData formMsg appMsg
    , int : InternalControlData formMsg appMsg
    , float : InternalControlData formMsg appMsg
    , char : InternalControlData formMsg appMsg
    , string : InternalControlData formMsg appMsg
    , overrides : Dict Path (InternalControlData formMsg appMsg)
    , viewFeedback : String -> H.Html appMsg
    , viewControl : Bool -> List (H.Html appMsg) -> List (H.Html appMsg)
    , viewTopLevel :
        { switchActiveField : Int -> appMsg
        , activeField : Int
        , fieldViews : List (H.Html appMsg)
        , result : Result (Dict.Dict Path (List String)) output
        }
        -> List (H.Html appMsg)
    , msgToAppMsg : Msg formMsg -> appMsg
    , outputGadget : IR.Gadget output
    }

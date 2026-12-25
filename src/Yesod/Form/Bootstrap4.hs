{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE NamedFieldPuns    #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes       #-}
{-# LANGUAGE TypeFamilies      #-}
{-# LANGUAGE TypeOperators     #-}
{-# OPTIONS_GHC -Wno-partial-fields #-}

-- | this program based on Yesod.Form.Bootstrap3 of yesod-form
-- yesod-form under MIT license, author is Michael Snoyman <michael@snoyman.com>

module Yesod.Form.Bootstrap4
  ( renderBootstrap4
  , renderBootstrap4With
  , BootstrapFormLayout(..)
  , BootstrapGridOptions(..)
  , bfs
  , bfsFile
  , bfsCheck
  , boolFieldBootstrap4
  , checkboxesFieldBootstrap4
  , checkboxesFieldListBootstrap4
  , radioFieldBootstrap4
  , radioFieldListBootstrap4
  , withPlaceholder
  , withAutofocus
  , withLargeInput
  , withSmallInput
  , bootstrapSubmit
  , mbootstrapSubmit
  , BootstrapSubmit(..)
  ) where

import           Control.Arrow                 (second)
import           Data.List                     (find, partition)
import           Data.Maybe                    (isJust)
import           Data.String                   (IsString (..))
import           Data.Text                     (Text)
import qualified Data.Text                     as T
import qualified Data.Text.Lazy                as TL
import           Text.Blaze.Html.Renderer.Text
import           Yesod.Core
import           Yesod.Form

bfs :: RenderMessage site msg => msg -> FieldSettings site
bfs msg
  = FieldSettings (SomeMessage msg) Nothing Nothing Nothing [("class", "form-control")]

bfsFile :: RenderMessage site msg => msg -> FieldSettings site
bfsFile msg
  = FieldSettings (SomeMessage msg) Nothing Nothing Nothing [("class", "form-control-file")]

-- | 'FieldSettings' for checkboxes and radio buttons.
-- Unlike 'bfs', this adds the @form-check-input@ CSS class instead of @form-control@.
bfsCheck :: RenderMessage site msg => msg -> FieldSettings site
bfsCheck msg
  = FieldSettings (SomeMessage msg) Nothing Nothing Nothing [("class", "form-check-input")]

-- | 'boolField' rendered using Bootstrap v4 conventions.
-- Each radio button is wrapped in @.form-check@.
-- Parsing is the same as 'boolField'.
boolFieldBootstrap4 :: (Monad m, RenderMessage (HandlerSite m) FormMessage) => Field m Bool
boolFieldBootstrap4 = boolField
  { fieldView = \theId name attrs val isReq ->
      let radio = checkOption "radio" theId name attrs isReq
          -- 値が無い時やパースに失敗した時は未選択として扱います。
          selected = either (const Nothing) Just val
          noneLabel = [whamlet|_{MsgSelectNone}|]
          yesLabel = [whamlet|_{MsgBoolYes}|]
          noLabel = [whamlet|_{MsgBoolNo}|]
      in [whamlet|
<div ##{theId}>
  $if not isReq
    ^{radio "none" (selected == Nothing) noneLabel}
  ^{radio "yes" (selected == Just True) yesLabel}
  ^{radio "no" (selected == Just False) noLabel}
|]
  }

-- | 'checkboxesFieldList' rendered using Bootstrap v4 conventions.
checkboxesFieldListBootstrap4 :: (Eq a, RenderMessage site msg)
  => [(msg, a)] -> Field (HandlerFor site) [a]
checkboxesFieldListBootstrap4 = checkboxesFieldBootstrap4 . optionsPairs

-- | 'checkboxesField' rendered using Bootstrap v4 conventions.
-- Each checkbox is wrapped in @.form-check@.
-- Unlike 'checkboxesField', this accepts grouped options too.
checkboxesFieldBootstrap4 :: Eq a
  => HandlerFor site (OptionList a) -> Field (HandlerFor site) [a]
checkboxesFieldBootstrap4 ioptlist = (multiSelectField (flattenOptions <$> ioptlist))
  { fieldView = \theId name attrs val _isReq -> do
      optlist <- handlerToWidget ioptlist
      let isSelected opt = either (const False) (optionInternalValue opt `elem`) val
          -- 1つ以上の選択を要求するフィールドでも個々の選択肢は任意なので、requiredは付けません。
          checkbox opt = checkOption "checkbox" theId name attrs False
            (optionExternalValue opt) (isSelected opt) (toWidget (toHtml (optionDisplay opt)))
      [whamlet|
<div ##{theId}>
  ^{optionGroupsWidget checkbox optlist}
|]
  }

-- | 'radioFieldList' rendered using Bootstrap v4 conventions.
radioFieldListBootstrap4 :: (Eq a, RenderMessage site FormMessage, RenderMessage site msg)
  => [(msg, a)] -> Field (HandlerFor site) a
radioFieldListBootstrap4 = radioFieldBootstrap4 . optionsPairs

-- | 'radioField' rendered using Bootstrap v4 conventions.
-- Each radio button is wrapped in @.form-check@.
-- Parsing is the same as 'radioField'.
radioFieldBootstrap4 :: (Eq a, RenderMessage site FormMessage)
  => HandlerFor site (OptionList a) -> Field (HandlerFor site) a
radioFieldBootstrap4 ioptlist = (selectField ioptlist)
  { fieldView = \theId name attrs val isReq -> do
      optlist <- handlerToWidget ioptlist
      let opts = concatMap snd (optionGroups optlist)
          -- パースに失敗した時は送信された値がそのまま入っています。
          selected = case val of
            Left raw -> Just raw
            Right x  -> optionExternalValue <$> find ((== x) . optionInternalValue) opts
          radio = checkOption "radio" theId name attrs isReq
          radioOption opt = radio
            (optionExternalValue opt) (selected == Just (optionExternalValue opt)) (toWidget (toHtml (optionDisplay opt)))
          noneSelected = selected `notElem` map (Just . optionExternalValue) opts
          noneLabel = [whamlet|_{MsgSelectNone}|]
      [whamlet|
<div ##{theId}>
  $if not isReq
    ^{radio "none" noneSelected noneLabel}
  ^{optionGroupsWidget radioOption optlist}
|]
  }

-- | グループの有無によらず選択肢を見出しとの組として取り出します。
-- `olOptions`はグループ化された`OptionList`に対しては部分関数なので使いません。
optionGroups :: OptionList a -> [(Maybe Text, [Option a])]
optionGroups (OptionList opts _)          = [(Nothing, opts)]
optionGroups (OptionListGrouped groups _) = [(Just groupLabel, opts) | (groupLabel, opts) <- groups]

-- | グループ化を解いた`OptionList`にします。
-- `multiSelectField`のパースはグループ化された`OptionList`を扱えないため、渡す前にこれを通します。
flattenOptions :: OptionList a -> OptionList a
flattenOptions (OptionListGrouped groups readExternal) = OptionList (concatMap snd groups) readExternal
flattenOptions optlist                                 = optlist

-- | 選択肢を並べます。グループ化されている場合はグループごとに`fieldset`で囲みます。
optionGroupsWidget :: (Option a -> WidgetFor site ()) -> OptionList a -> WidgetFor site ()
optionGroupsWidget optionWidget optlist = [whamlet|
$forall (mGroupLabel, opts) <- optionGroups optlist
  $maybe groupLabel <- mGroupLabel
    <fieldset>
      <legend .col-form-label>#{groupLabel}
      $forall opt <- opts
        ^{optionWidget opt}
  $nothing
    $forall opt <- opts
      ^{optionWidget opt}
|]

-- | Bootstrap v4の`.form-check`の形でチェックボックスやラジオボタンを1つ描画します。
checkOption
  :: Text -- ^ `input`の`type`
  -> Text -- ^ フィールドのid
  -> Text -- ^ フィールドのname
  -> [(Text, Text)] -- ^ フィールドに渡された属性
  -> Bool -- ^ `required`を付けるか
  -> Text -- ^ 選択肢の値
  -> Bool -- ^ 選択されているか
  -> WidgetFor site () -- ^ 選択肢のラベル
  -> WidgetFor site ()
checkOption inputType theId name attrs isReq value isChecked label = [whamlet|
<div .form-check>
  <input id=#{theId}-#{value} type=#{inputType} name=#{name} value=#{value} :isChecked:checked :isReq:required *{checkInputAttrs attrs}>
  <label .form-check-label for=#{theId}-#{value}>^{label}
|]

-- | 属性をチェックボックスやラジオボタン向けに正規化します。
-- `class`を1つにまとめて`form-check-input`を付け、
-- `bfs`などが付けるテキスト入力向けの`form-control`系のクラスは見た目を崩すので取り除きます。
checkInputAttrs :: [(Text, Text)] -> [(Text, Text)]
checkInputAttrs attrs = ("class", T.unwords ("form-check-input" : classes)) : otherAttrs
  where (classAttrs, otherAttrs) = partition ((== "class") . fst) attrs
        classes = concatMap (filter keep . T.words . snd) classAttrs
        keep c = c /= "form-check-input" && not ("form-control" `T.isPrefixOf` c)

withPlaceholder :: Text -> FieldSettings site -> FieldSettings site
withPlaceholder placeholder fs = fs { fsAttrs = newAttrs }
  where newAttrs = ("placeholder", placeholder) : fsAttrs fs

-- | Add an autofocus attribute to a field.
withAutofocus :: FieldSettings site -> FieldSettings site
withAutofocus fs = fs { fsAttrs = newAttrs }
  where newAttrs = ("autofocus", "autofocus") : fsAttrs fs

-- | Add the @input-lg@ CSS class to a field.
withLargeInput :: FieldSettings site -> FieldSettings site
withLargeInput fs = fs { fsAttrs = newAttrs }
  where newAttrs = addClass "form-control-lg" (fsAttrs fs)

-- | Add the @input-sm@ CSS class to a field.
withSmallInput :: FieldSettings site -> FieldSettings site
withSmallInput fs = fs { fsAttrs = newAttrs }
  where newAttrs = addClass "form-control-sm" (fsAttrs fs)

data BootstrapGridOptions = ColXs !Int | ColSm !Int | ColMd !Int | ColLg !Int | ColXl !Int
  deriving (Eq, Ord, Show, Read)

toColumn :: BootstrapGridOptions -> String
toColumn (ColXs columns) = "col-xs-" ++ show columns
toColumn (ColSm columns) = "col-sm-" ++ show columns
toColumn (ColMd columns) = "col-md-" ++ show columns
toColumn (ColLg columns) = "col-lg-" ++ show columns
toColumn (ColXl columns) = "col-xl-" ++ show columns

toOffset :: BootstrapGridOptions -> String
toOffset (ColXs columns) = "col-xs-offset-" ++ show columns
toOffset (ColSm columns) = "col-sm-offset-" ++ show columns
toOffset (ColMd columns) = "col-md-offset-" ++ show columns
toOffset (ColLg columns) = "col-lg-offset-" ++ show columns
toOffset (ColXl columns) = "col-Xl-offset-" ++ show columns

addGO :: BootstrapGridOptions -> BootstrapGridOptions -> BootstrapGridOptions
addGO (ColXs a) (ColXs b) = ColXs (a+b)
addGO (ColSm a) (ColSm b) = ColSm (a+b)
addGO (ColMd a) (ColMd b) = ColMd (a+b)
addGO (ColLg a) (ColLg b) = ColLg (a+b)
addGO a b                 | a > b = addGO b a
addGO (ColXs a) other     = addGO (ColSm a) other
addGO (ColSm a) other     = addGO (ColMd a) other
addGO (ColMd a) other     = addGO (ColLg a) other
addGO _     _             = error "Yesod.Form.Bootstrap.addGO: never here"

-- | The layout used for the bootstrap form.
data BootstrapFormLayout = BootstrapBasicForm | BootstrapInlineForm |
  BootstrapHorizontalForm
  { bflLabelOffset :: !BootstrapGridOptions
  , bflLabelSize   :: !BootstrapGridOptions
  , bflInputOffset :: !BootstrapGridOptions
  , bflInputSize   :: !BootstrapGridOptions
  }
  deriving (Eq, Ord, Show, Read)

-- | Render the given form using Bootstrap v4 conventions.
--
-- Fields whose label contains @radio@ or @checkbox@ are rendered as a single check input.
-- This heuristic is kept for backward compatibility.
-- Use 'renderBootstrap4With' to choose the fields explicitly.
--
-- The heuristic also matches fields which have multiple inputs, like 'boolFieldBootstrap4',
-- and they are broken when they are rendered as a single check input.
-- Use 'renderBootstrap4With' if the label of such a field contains @radio@ or @checkbox@.
renderBootstrap4 :: Monad m => BootstrapFormLayout -> FormRender m a
renderBootstrap4 = renderBootstrap4With inputTypeBoolOrCheckBox

-- | Render the given form using Bootstrap v4 conventions.
-- The fields the predicate accepts are rendered as a single check input:
-- the input comes first and its label follows, both wrapped in @.form-check@.
-- Use this for 'checkBoxField' with 'bfsCheck'.
--
-- > renderBootstrap4With ((== "agree") . fvId) BootstrapBasicForm $
-- >   areq checkBoxField (bfsCheck ("I agree" :: Text)) { fsId = Just "agree" } Nothing
--
-- Fields which have multiple inputs, like 'boolFieldBootstrap4', must not be accepted by the predicate,
-- because they wrap each input in @.form-check@ by themselves.
renderBootstrap4With :: Monad m
  => (FieldView (HandlerSite m) -> Bool) -> BootstrapFormLayout -> FormRender m a
renderBootstrap4With isCheckInput formLayout aform fragment = do
  (res, views') <- aFormToForm aform
  let views = views' []
      widget = [whamlet|
#{fragment}
$forall view <- views
  $if isCheckInput view
    ^{renderCheckInput view}
  $else
    ^{renderGroupInput view formLayout}
|]
  return (res, widget)

renderCheckInput :: FieldView site -> WidgetFor site ()
renderCheckInput view = [whamlet|
<div .form-check :isJust (fvErrors view):.is-invalid>
  ^{fvInput view}
  <label .form-check-label for=#{fvId view}>#{fvLabel view}
  ^{helpWidget view}
|]

renderGroupInput :: FieldView site -> BootstrapFormLayout -> WidgetFor site ()
renderGroupInput view formLayout = [whamlet|
$case formLayout
  $of BootstrapBasicForm
    $if fvId view /= bootstrapSubmitId
      <label for=#{fvId view}>#{fvLabel view}
    ^{fvInput view}
    ^{helpWidget view}
  $of BootstrapInlineForm
    $if fvId view /= bootstrapSubmitId
      <label .sr-only for=#{fvId view}>#{fvLabel view}
    ^{fvInput view}
    ^{helpWidget view}
  $of BootstrapHorizontalForm labelOffset labelSize inputOffset inputSize
    $if fvId view /= bootstrapSubmitId
      <div .row>
        <label
          .#{toOffset labelOffset}
          .#{toColumn labelSize}
          for=#{fvId view}>#{fvLabel view}
        <div .#{toOffset inputOffset} .#{toColumn inputSize}>
          ^{fvInput view}
          ^{helpWidget view}
    $else
      <div
        .#{toOffset (addGO inputOffset (addGO labelOffset labelSize))}
        .#{toColumn inputSize}>
        ^{fvInput view}
        ^{helpWidget view}
|]

-- | 入力されたフィールドがcheck形式である必要があるか判定する
-- HTMLの内容を`Monad`の範囲で見る方法が分からなかったため,ワークアラウンドとしてlabelの内容を見て判断します
inputTypeBoolOrCheckBox :: FieldView site -> Bool
inputTypeBoolOrCheckBox FieldView{fvLabel}
  = let textLabel = renderHtml fvLabel
    in "radio" `TL.isInfixOf` textLabel || "checkbox" `TL.isInfixOf` textLabel

-- | (Internal) Render a help widget for tooltips and errors.
-- .invalid-feedbackを必ず表示する
-- bootstrap 4.1の書式ではinputがerrorでなければエラーメッセージが出ませんが
-- yesod-formのAPIではfvInput自体を弄るのが困難ですし
-- yesod-formのAPI上fvErrorsが存在する時は常にエラーメッセージは表示させるべきなので汚いやり方ですが
-- styleを上書きして常に表示します
helpWidget :: FieldView site -> WidgetFor site ()
helpWidget view = [whamlet|
$maybe err <- fvErrors view
  <div .invalid-feedback style="display: block;">
    #{err}
$maybe tt <- fvTooltip view
  <small .form-text .text-muted>
    #{tt}
|]

-- | How the 'bootstrapSubmit' button should be rendered.
data BootstrapSubmit msg =
  BootstrapSubmit
  { bsValue   :: msg -- ^ The text of the submit button.
  , bsClasses :: Text -- ^ Classes added to the @\<button>@.
  , bsAttrs   :: [(Text, Text)] -- ^ Attributes added to the @\<button>@.
  } deriving (Eq, Ord, Show, Read)

instance IsString msg => IsString (BootstrapSubmit msg) where
  fromString msg = BootstrapSubmit (fromString msg) "btn-primary" []

-- | A Bootstrap v4 submit button disguised as a field for
-- convenience.  For example, if your form currently is:
--
-- > Person <$> areq textField "Name"  Nothing
-- >    <*> areq textField "Surname" Nothing
--
-- Then just change it to:
--
-- > Person <$> areq textField "Name"  Nothing
-- >    <*> areq textField "Surname" Nothing
-- >    <*  bootstrapSubmit ("Register" :: BootstrapSubmit Text)
--
-- (Note that '<*' is not a typo.)
--
-- Alternatively, you may also just create the submit button
-- manually as well in order to have more control over its
-- layout.
bootstrapSubmit :: (RenderMessage site msg, HandlerSite m ~ site, MonadHandler m) =>
  BootstrapSubmit msg -> AForm m ()
bootstrapSubmit = formToAForm . fmap (second return) . mbootstrapSubmit

-- | Same as 'bootstrapSubmit' but for monadic forms.  This isn't
-- as useful since you're not going to use 'renderBootstrap4'
-- anyway.
mbootstrapSubmit :: (RenderMessage site msg, HandlerSite m ~ site, MonadHandler m) =>
  BootstrapSubmit msg -> MForm m (FormResult (), FieldView site)
mbootstrapSubmit (BootstrapSubmit msg classes attrs) =
  let res = FormSuccess ()
      widget = [whamlet|<button class="btn #{classes}" type=submit *{attrs}>_{msg}|]
      fv  = FieldView
            { fvLabel    = ""
            , fvTooltip  = Nothing
            , fvId       = bootstrapSubmitId
            , fvInput    = widget
            , fvErrors   = Nothing
            , fvRequired = False
            }
  in return (res, fv)

-- | A royal hack.  Magic id used to identify whether a field
-- should have no label.  A valid HTML4 id which is probably not
-- going to clash with any other id should someone use
-- 'bootstrapSubmit' outside 'renderBootstrap4'.
bootstrapSubmitId :: Text
bootstrapSubmitId = "b:ootstrap___unique__:::::::::::::::::submit-id"

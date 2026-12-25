[![Hackage](https://img.shields.io/hackage/v/yesod-form-bootstrap4.svg)](https://hackage.haskell.org/package/yesod-form-bootstrap4)
[![yesod-form-bootstrap4 on Stackage LTS](http://stackage.org/package/yesod-form-bootstrap4/badge/lts)](http://stackage.org/lts/package/yesod-form-bootstrap4)
[![test](https://github.com/ncaq/yesod-form-bootstrap4/actions/workflows/test.yml/badge.svg)](https://github.com/ncaq/yesod-form-bootstrap4/actions/workflows/test.yml)

# yesod-form-bootstrap4

This program replace [yesod-form](https://www.stackage.org/package/yesod-form) to Bootstrap v4.

# Checkboxes and radios

Bootstrap v4 checkbox and radio layout is different from other inputs.
[Forms · Bootstrap](https://getbootstrap.com/docs/4.6/components/forms/#checkboxes-and-radios)

The fields of yesod-form do not render that layout,
and `renderBootstrap4` can not know which field is a checkbox.
So you have to opt in.

## Fields which have multiple inputs

Replace the fields of yesod-form with the fields of this package.
They wrap each input in `.form-check`.

| yesod-form            | yesod-form-bootstrap4           |
| --------------------- | ------------------------------- |
| `boolField`           | `boolFieldBootstrap4`           |
| `checkboxesField`     | `checkboxesFieldBootstrap4`     |
| `checkboxesFieldList` | `checkboxesFieldListBootstrap4` |
| `radioField`          | `radioFieldBootstrap4`          |
| `radioFieldList`      | `radioFieldListBootstrap4`      |

~~~hs
areq boolFieldBootstrap4 (bfsCheck ("Public" :: Text)) Nothing
~~~

These fields put the `form-check-input` class on their inputs and drop `form-control`,
so both `bfsCheck` and `bfs` work.

## Single checkbox

`checkBoxField` is a single input, and its label has to follow the input.
Tell the renderer which field is a single checkbox with `renderBootstrap4With`.

~~~hs
renderBootstrap4With ((== "agree") . fvId) BootstrapBasicForm $
  areq checkBoxField (bfsCheck ("I agree" :: Text)) { fsId = Just "agree" } Nothing
~~~

`renderBootstrap4` keeps the old heuristic for backward compatibility.
It treats a field as a single checkbox when its label contains `radio` or `checkbox`.
The fields which have multiple inputs are broken when they are treated as a single checkbox,
so use `renderBootstrap4With` if the label of such a field contains these words.

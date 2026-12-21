<!-- omit from toc -->
# Feature: Clear command line help 

bbt goal to have an almost zero effort learning curve rely also on a clear command line help.

_Table of Contents:_
- [Scenario: calling bbt without parameter or with -h put the normal help](#scenario-calling-bbt-without-parameter-or-with--h-put-the-normal-help)
- [Scenario: filtering help](#scenario-filtering-help)
- [Scenario: matching help](#scenario-matching-help)
- [Scenario: others help](#scenario-others-help)
- [Scenario: On\_All help](#scenario-on_all-help)
- [Scenario: tutorial generation](#scenario-tutorial-generation)
- [Scenario: example generation](#scenario-example-generation)
- [Scenario: grammar generation](#scenario-grammar-generation)
- [Scenario: listing keywords](#scenario-listing-keywords)

## Scenario: calling bbt without parameter or with -h put the normal help
- When I run `./bbt` or `./bbt help` or `./bbt he`
- then the output contains file `../docs/help/base.txt`
- and  the output contains `bbt version 1.2.3` (ignoring version)

(The trailing .* keeps the test happy with a version such as 3.2.2-dev)

## Scenario: filtering help
- When I run `./bbt he filtering` 
- then the output is equal to file `../docs/help/filtering.txt`

## Scenario: matching help
- When I run `./bbt help matching` 
- then the output is equal to file `../docs/help/matching.txt`

## Scenario: ignoring help
- When I run `./bbt help ignoring` 
- then the output is equal to file `../docs/help/ignoring.txt`

## Scenario: others help
- When I run `./bbt help other` 
- then the output is equal to file `../docs/help/other.txt`

## Scenario: On_All help
- When I run `./bbt help on_all` 
- then the output contains file `../docs/help/base.txt`
- and  the output contains file `../docs/help/filtering.txt`
- and  the output contains file `../docs/help/matching.txt`
- and  the output contains file `../docs/help/ignoring.txt`
- and  the output contains file `../docs/help/other.txt`

## Scenario: tutorial generation

- When I run `./bbt help tutorial` 
- then the output is equal to file `../docs/help/tutorial.md`


## Scenario: example generation

- When I run `./bbt help example` 
- then the output is equal to file `../docs/help/example.md`
 
## Scenario: grammar generation
- Given the file `expected_grammar`
~~~
| Prep  |         |Subject |       Verb       | Object |         Action          | Code block expected | Use Example |  
|-------|---------|--------|------------------|--------|-------------------------|---------------------|-------------|  
| Given |         |        | is          | `file`            | CHECK_FILE_EXISTENCE       |            | - Given there is a `config.ini` file |  
| Given |         |        | is          | `dir`             | CHECK_DIR_EXISTENCE        |            | - Given there is a `dir1` directory |  
| Given | new     | `file` | containing  | `text`            | ERASE_AND_CREATE           |            | - Given the new file `config.ini` containing `lang=it` |  
| Given |         | `file` | containing  | `text`            | CREATE_IF_NONE             |            | - Given the file `config.ini` containing `lang=it` |  
| Given | new     | `file` | containing  |                   | ERASE_AND_CREATE           |     X      | - Given the new file `config.ini` containing <followed by code fenced lines> |  
| Given |         | `file` | containing  |                   | CREATE_IF_NONE             |     X      | - Given the file `config.ini` containing <followed by code fenced lines> |  
| Given | new     | `file` |             |                   | ERASE_AND_CREATE           |     X      | - Given the new file `config.ini` <followed by code fenced lines> |  
| Given |         | `file` |             |                   | CREATE_IF_NONE             |     X      | - Given the file `config.ini` <followed by code fenced lines> |  
| Given | new     | `dir`  |             |                   | ERASE_AND_CREATE           |            | - Given the new directory `dir1` |  
| Given |         | `dir`  |             |                   | CREATE_IF_NONE             |            | - Given the directory `dir1` |  
| Given |         |        | run         | `text`            | RUN_CMD                    |            | - Given I [successfully] run [shell] `cmd` |  
| When  |         |        | run         | `text`            | RUN_CMD                    |            | - When I [successfully] run [shell] `cmd` |  
| Then  |         |        | run         | `text`            | RUN_CMD                    |            | - Then I [successfully] run [shell] `cmd` |  
| Given |         | `text` | fail        |                   | RUN_WITH_ERROR             |            | - Given `xmllint mismatched_tag.xml` fails |  
| Then  |         | `text` | fail        |                   | RUN_WITH_ERROR             |            | - Then `xmllint mismatched_tag.xml` fails |  
| Given |         | `var`  | is          | `text`            | SET_ENV_VAR                |            | - Given the environment variable `LANG` is `C` |  
| Given |         | `var`  | is          |                   | SET_ENV_VAR                |            | - Given the environment variable `NO_COLOR` is set |  
| When  |         |        | run         | `cmd` [or `cmd`]* | RUN_CMD                    |            | - When I [successfully] run [shell] `cmd` or `cmd2` or `cmd3` |  
| When  |         |        | type        | `text`            | TYPE_TEXT                  |            | - When I type `Y` |  
| When  |         |        | enter       | `text`            | ENTER_TEXT                 |            | - When I enter `Y` |  
| Then  |         |        | is          | `file`            | CHECK_FILE_EXISTENCE       |            | - Then there is a  `config.ini` file |  
| Then  |         |        | is          | `dir`             | CHECK_DIR_EXISTENCE        |            | - Then there is a  `dir1` directory |  
| Then  |         |        | get         | error             | ERROR_RETURN_CODE          |            | - Then I get error |  
| Then  |         |        | is          | error             | ERROR_RETURN_CODE          |            | - Then there is an error |  
| Then  |         | output | is          | `text`            | OUTPUT_IS                  |            | - Then the output is `msg` |  
| Then  |         | output | is          | `file`            | OUTPUT_IS                  |            | - Then the output is equal to file `expected.txt` |  
| Then  |         | output | is          |                   | OUTPUT_IS                  |     X      | - Then the output is equal to <followed by code fenced lines> |  
| Then  |         |        | get         | `text`            | OUTPUT_IS                  |            | - Then I get `msg` |  
| Then  |         |        | get         | `file`            | OUTPUT_IS                  |            | - Then I get file `flowers2.txt` |  
| Then  |         |        | get         |                   | OUTPUT_IS                  |     X      | - Then I get <followed by code fenced lines> |  
| Then  |         | output | contains    | `text`            | OUTPUT_CONTAINS            |            | - Then the output contains `msg` |  
| Then  |         | output | contains    | `file`            | OUTPUT_CONTAINS            |            | - Then the output contains `snippet.txt` file |  
| Then  |         | output | contains    |                   | OUTPUT_CONTAINS            |     X      | - Then the output contains <followed by code fenced lines> |  
| Then  |         | output | matches     | `text`            | OUTPUT_MATCHES             |            | - Then the output matches `[:digit:]*.[:digit:]*` |  
| Then  |         | `file` | matches     | `text`            | FILE_MATCHES               |            | - Then the file `list` matches `*.string.*` |  
| Then  |         | `file` | is          | `text`            | FILE_IS                    |            | - Then the file `list` is `mode=silent` |  
| Then  |         | `file` | is          | `file`            | FILE_IS                    |            | - Then the file `list` is equal to file `expected/list` |  
| Then  |         | `file` | is          |                   | FILE_IS                    |     X      | - Then the file `list` is <followed by code fenced lines> |  
| Then  |         | `file` | contains    | `text`            | FILE_CONTAINS              |            | - Then the file `list` contains `--version` |  
| Then  |         | `file` | contains    | `file`            | FILE_CONTAINS              |            | - Then the file `list` contains `snippet.txt` file |  
| Then  |         | `file` | contains    |                   | FILE_CONTAINS              |     X      | - Then the file `list` contains <followed by code fenced lines> |  
| Then  |         | stderr | is          | `text`            | STDERR_IS                  |            | - Then the error output is `msg` |  
| Then  |         | stderr | is          | `file`            | STDERR_IS                  |            | - Then the error output is equal to file `expected.txt` |  
| Then  |         | stderr | is          |                   | STDERR_IS                  |     X      | - Then the error output is <followed by code fenced lines> |  
| Then  |         | stderr | contains    | `text`            | STDERR_CONTAINS            |            | - Then the error output contains `msg` |  
| Then  |         | stderr | contains    | `file`            | STDERR_CONTAINS            |            | - Then the error output contains file `snippet.txt` |  
| Then  |         | stderr | contains    |                   | STDERR_CONTAINS            |     X      | - Then the error output contains <followed by code fenced lines> |  
| Then  |         |        | is          | error output      | STDERR_NOT_EMPTY           |            | - Then there is error output |  
| Then  |         |        | get         | error output      | STDERR_NOT_EMPTY           |            | - Then I get error output |  
| Then  |         |        | is          | output            | OUTPUT_NOT_EMPTY           |            | - Then there is output |  
| Then  |         |        | get         | output            | OUTPUT_NOT_EMPTY           |            | - Then I get output |  
| Then  |         | exit   | is          | `text`            | EXIT_CODE_IS               |            | - Then the exit code is `2` |  
| Then  |         | window | appears     |                   | GUI_WINDOW_APPEARS         |            | - Then a window appears / a `title` window appears |  
| Then  |         |        | is          | `window name`     | GUI_WINDOW_APPEARS         |            | - Then there is a window named `title` |  
| Then  |         |        | appears     |                   | GUI_DIALOG_APPEARS         |            | - Then a `name` dialog eventually appears |  
| Then  |         |        | is          | `widget name`     | GUI_WIDGET_EXISTS          |            | - Then there is a `role` named `name` |  
| Then  |         |        | is          | enabled | disabled | selected
                                                             | GUI_WIDGET_STATE           |            | - Then the `name` `role` is enabled / disabled / selected / checked |  
| Then  |         |        | contains    | `text`            | GUI_WIDGET_CONTAINS        |            | - Then the `name` `role` contains `text` |  
| Then  |         |        | contains    | `widget name`     | GUI_WIDGET_CONTAINS_WIDGET |            | - Then the `Bass` region contains the `Volume` slider |  
| Then  |         |        | is          | empty             | GUI_WIDGET_EMPTY           |            | - Then the `name` `role` is empty |  
| Then  |         |        | has         | `<n>` items       | GUI_WIDGET_ITEM_COUNT      |            | - Then the `name` `role` has `<n>` items |  
| Then  |         | window | contains    | `text`            | GUI_WINDOW_CONTAINS        |            | - Then the window contains `text` |  
| When  |         |        | press       | `text`            | GUI_PRESS_WIDGET           |            | - When I press the `name` `role` |  
| When  |         |        | set         | `text`            | GUI_SET_VALUE              |            | - When I set the `name` `role` to `value` |  
| Then  |         |        | set         | `text`            | GUI_SET_VALUE              |            | - Then I set the `name` `role` to `value` |  
| When  |         |        | increment   | `text`            | GUI_INCREMENT_WIDGET       |            | - When I increment the `name` spinbutton |  
| Then  |         |        | increment   | `text`            | GUI_INCREMENT_WIDGET       |            | - Then I increment the `name` spinbutton |  
| When  |         |        | decrement   | `text`            | GUI_DECREMENT_WIDGET       |            | - When I decrement the `name` spinbutton |  
| Then  |         |        | decrement   | `text`            | GUI_DECREMENT_WIDGET       |            | - Then I decrement the `name` spinbutton |  
| When  |         |        | close       | `window name`     | GUI_CLOSE_WINDOW           |            | - When I close the window / the `title` window |  
| Then  |         |        | close       | `window name`     | GUI_CLOSE_WINDOW           |            | - Then I close the window / the `title` window |  
| When  |         |        | type        | `widget name`     | GUI_TYPE_INTO              |            | - When I type `text` into the `name` textbox |  
| When  |         |        | enter       | `widget name`     | GUI_ENTER_INTO             |            | - When I enter `text` into the `name` textbox |  
| Then  |         |        | enter       | `widget name`     | GUI_ENTER_INTO             |            | - Then I enter `text` into the `name` textbox |  
~~~
- When I run `./bbt help grammar` 
- then the output is equal to file `expected_grammar`

## Scenario: listing keywords
- Given the file `expected_keywords`
~~~
- given
- when
- then
- and
- but
- run
- running
- shell
- type
- enter
- fail
- fails
- executable
- get
- new
- no
- not
- dont
- doesnt
- doesn't
- error
- exit
- environment
- is
- or
- output
- contain
- contains
- containing
- matches
- match
- successfully
- file
- dir
- directory
- unordered
- window
- appears
- button
- textbox
- checkbox
- dialog
- menubar
- menu
- menuitem
- status
- press
- close
- select
- focus
- key
- eventually
- enabled
- disabled
- into
- list
- listitem
- listbox
- option
- slider
- region
- in
- spinbutton
- increment
- decrement
- set
- to
- selected
- checked
- empty
- has
- items
- item
~~~
- When I run `./bbt help keywords` 
- then the output is equal to file `expected_keywords`


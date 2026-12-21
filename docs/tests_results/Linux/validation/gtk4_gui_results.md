
# Document: [ToDoMVC.md](../../../../Apps/ToDoMVC/ToDoMVC.md)  
  ## Feature: Adding a task  
   ### Scenario: [the creation line is ready for a new task](../../../../Apps/ToDoMVC/ToDoMVC.md): 
   - OK : Given there is no file `todos.state`  
   - **NOK** : Then a window appears (../ToDoMVC.md:210:)  
../ToDoMVC.md:210: Error: no window appears (expected title: """)
   - OK : And there is a textbox named `New task`  
   - OK : And there is a button named `Create`  
   - OK : And the `Show Done List` checkbox is checked  
   - OK : And there is a list named `To do`  
   - OK : And the `To do` list is empty  
   - OK : And there is a list named `Done`  
   - OK : And the `Done` list is empty  
   - [ ] scenario   [the creation line is ready for a new task](../../../../Apps/ToDoMVC/ToDoMVC.md) **fails**  

   ### Scenario: [the user adds a task](../../../../Apps/ToDoMVC/ToDoMVC.md): 
   - OK : When I type `Buy milk` into the `New task` textbox  
   - OK : And I press the `Create` button  
   - OK : Then the `To do` list contains `Buy milk`  
   - OK : And the window contains `Buy milk`  
   - OK : And the `Done` list is empty  
   - OK : And the `New task` textbox is empty  
   - [X] scenario   [the user adds a task](../../../../Apps/ToDoMVC/ToDoMVC.md) pass  

   ### Scenario: [the user adds several tasks, and validating the field creates one](../../../../Apps/ToDoMVC/ToDoMVC.md): 
   - OK : When I enter `Water the plants` into the `New task` textbox  
   - OK : Then the `To do` list contains `Water the plants`  
   - OK : And the `To do` list has `2` items  
   - OK : When I press the `Create` button  
   - OK : Then the `To do` list has `2` items  
   - OK : And the window contains `2 items left`  
   - [X] scenario   [the user adds several tasks, and validating the field creates one](../../../../Apps/ToDoMVC/ToDoMVC.md) pass  

   ### Scenario: [a duplicate title is refused](../../../../Apps/ToDoMVC/ToDoMVC.md): 
   - OK : When I enter `Buy milk` into the `New task` textbox  
   - OK : Then the `To do` list has `2` items  
   - OK : And the `To do` list contains `Buy milk`  
   - OK : Then I close the window  
   - [X] scenario   [a duplicate title is refused](../../../../Apps/ToDoMVC/ToDoMVC.md) pass  

  ## Feature: Completing a task  
   ### Scenario: [a completed todo moves to the Done list](../../../../Apps/ToDoMVC/ToDoMVC.md): 
   - OK : Given there is no file `todos.state`  
   - OK : And I enter `Buy milk` into the `New task` textbox  
   - OK : Then the `Complete` button is disabled  
   - OK : When I select the `Buy milk` listitem  
   - OK : Then the `Complete` button is enabled  
   - OK : When I press the `Complete` button  
   - OK : Then the `To do` list is empty  
   - OK : And the `Done` list contains `Buy milk`  
   - OK : And the window contains `0 items left`  
   - [X] scenario   [a completed todo moves to the Done list](../../../../Apps/ToDoMVC/ToDoMVC.md) pass  

   ### Scenario: [completing several tasks](../../../../Apps/ToDoMVC/ToDoMVC.md): 
   - OK : When I enter `Water the plants` into the `New task` textbox  
   - OK : And I enter `Book the dentist` into the `New task` textbox  
   - OK : Then the `To do` list has `2` items  
   - OK : When I select the `Water the plants` listitem  
   - OK : And I press the `Complete` button  
   - OK : Then the `Done` list contains `Water the plants`  
   - OK : And the `To do` list has `1` item  
   - OK : And the window contains `1 item left`  
   - OK : When I select the `Book the dentist` listitem  
   - OK : And I press the `Complete` button  
   - OK : Then the `Done` list contains `Book the dentist`  
   - OK : And the `To do` list is empty  
   - OK : And the window contains `0 items left`  
   - OK : Then I close the window  
   - [X] scenario   [completing several tasks](../../../../Apps/ToDoMVC/ToDoMVC.md) pass  

  ## Feature: Purging completed tasks  
   ### Scenario: [forget deletes the done todos for good](../../../../Apps/ToDoMVC/ToDoMVC.md): 
   - OK : Given there is no file `todos.state`  
   - OK : And I enter `Buy milk` into the `New task` textbox  
   - OK : And I enter `Water the plants` into the `New task` textbox  
   - OK : And I select the `Buy milk` listitem  
   - OK : And I press the `Complete` button  
   - OK : Then the `Done` list contains `Buy milk`  
   - OK : When I press the `Forget` button  
   - OK : Then the `Done` list is empty  
   - OK : And the `To do` list contains `Water the plants`  
   - [X] scenario   [forget deletes the done todos for good](../../../../Apps/ToDoMVC/ToDoMVC.md) pass  

   ### Scenario: [a purged todo never comes back](../../../../Apps/ToDoMVC/ToDoMVC.md): 
   - OK : When I close the application window  
   - OK : Then the `Done` list is empty  
   - OK : And the `To do` list contains `Water the plants`  
   - OK : And the window does not contain `Buy milk`  
   - OK : And I close the window  
   - [X] scenario   [a purged todo never comes back](../../../../Apps/ToDoMVC/ToDoMVC.md) pass  

  ## Feature: Editing a task  
   ### Scenario: [the edition actions wait for a selection](../../../../Apps/ToDoMVC/ToDoMVC.md): 
   - OK : Given there is no file `todos.state`  
   - OK : Then a window named `ToDoMVC` appears  
   - OK : And the `Edit` button is disabled  
   - OK : And the `Delete` button is disabled  
   - [X] scenario   [the edition actions wait for a selection](../../../../Apps/ToDoMVC/ToDoMVC.md) pass  

   ### Scenario: [the user edits the second item, and that one is edited](../../../../Apps/ToDoMVC/ToDoMVC.md): 
   - OK : When I enter `Buy milk` into the `New task` textbox  
   - OK : And I enter `Water the plants` into the `New task` textbox  
   - OK : And I enter `Book the dentist` into the `New task` textbox  
   - OK : Then the `Edit` button is disabled  
   - OK : When I select the `Water the plants` listitem  
   - OK : Then the `Edit` button is enabled  
   - OK : When I press the `Edit` button  
   - OK : Then there is a textbox named `Edit todo`  
   - OK : When I type `Water the roses` into the `Edit todo` textbox  
   - OK : And I select the `Buy milk` listitem  
   - OK : Then the `To do` list contains `Water the roses`  
   - OK : And the `To do` list does not contain `Water the plants`  
   - OK : Then I close the window  
   - [X] scenario   [the user edits the second item, and that one is edited](../../../../Apps/ToDoMVC/ToDoMVC.md) pass  

  ## Feature: Deleting a task  
   ### Scenario: [delete removes the selected todo and selects the next one](../../../../Apps/ToDoMVC/ToDoMVC.md): 
   - OK : Given there is no file `todos.state`  
   - OK : And I enter `Buy milk` into the `New task` textbox  
   - OK : And I enter `Water the plants` into the `New task` textbox  
   - OK : And I enter `Book the dentist` into the `New task` textbox  
   - OK : When I select the `Water the plants` listitem  
   - OK : And I press the `Delete` button  
   - OK : Then the `To do` list has `2` items  
   - OK : And the window does not contain `Water the plants`  
   - OK : And the `Edit` button is enabled  
   - [X] scenario   [delete removes the selected todo and selects the next one](../../../../Apps/ToDoMVC/ToDoMVC.md) pass  

   ### Scenario: [deleting the last of the list clears the selection](../../../../Apps/ToDoMVC/ToDoMVC.md): 
   - OK : When I select the `Book the dentist` listitem  
   - OK : And I press the `Delete` button  
   - OK : Then the `To do` list has `1` item  
   - OK : And the `Edit` button is disabled  
   - OK : Then I close the window  
   - [X] scenario   [deleting the last of the list clears the selection](../../../../Apps/ToDoMVC/ToDoMVC.md) pass  

  ## Feature: Showing the done list  
   ### Scenario: [the done zone follows the show control](../../../../Apps/ToDoMVC/ToDoMVC.md): 
   - OK : Given there is no file `todos.state`  
   - OK : And I enter `Buy milk` into the `New task` textbox  
   - OK : And I select the `Buy milk` listitem  
   - OK : And I press the `Complete` button  
   - OK : Then the `Done` list contains `Buy milk`  
   - OK : When I press the `Show Done List` checkbox  
   - OK : Then the `Show Done List` checkbox is not checked  
   - OK : And the window does not contain `Buy milk`  
   - OK : When I press the `Show Done List` checkbox  
   - OK : Then the `Show Done List` checkbox is checked  
   - OK : And the `Done` list contains `Buy milk`  
   - [X] scenario   [the done zone follows the show control](../../../../Apps/ToDoMVC/ToDoMVC.md) pass  

   ### Scenario: [unchecking show clears a selection held by the done zone](../../../../Apps/ToDoMVC/ToDoMVC.md): 
   - OK : When I select the `Buy milk` listitem  
   - OK : Then the `Delete` button is enabled  
   - OK : When I press the `Show Done List` checkbox  
   - OK : Then the `Delete` button is disabled  
   - OK : When I press the `Show Done List` checkbox  
   - OK : Then the `Edit` button is disabled  
   - OK : And the `Done` list contains `Buy milk`  
   - OK : Then I close the window  
   - [X] scenario   [unchecking show clears a selection held by the done zone](../../../../Apps/ToDoMVC/ToDoMVC.md) pass  

  ## Feature: Restarting  
   ### Scenario: [the todos and the show state survive a restart](../../../../Apps/ToDoMVC/ToDoMVC.md): 
   - OK : Given there is no file `todos.state`  
   - OK : And I enter `Buy milk` into the `New task` textbox  
   - OK : And I enter `Water the plants` into the `New task` textbox  
   - OK : And I select the `Buy milk` listitem  
   - OK : And I press the `Complete` button  
   - OK : And I press the `Show Done List` checkbox  
   - OK : Then the `Show Done List` checkbox is not checked  
   - OK : When I close the application window  
   - OK : Then the `To do` list contains `Water the plants`  
   - OK : And the `To do` list has `1` item  
   - OK : And the `Show Done List` checkbox is not checked  
   - OK : And the window contains `1 item left`  
   - OK : Then I close the window  
   - [X] scenario   [the todos and the show state survive a restart](../../../../Apps/ToDoMVC/ToDoMVC.md) pass  


## Summary : **Fail**
   - [ ] scenario   [the creation line is ready for a new task](../../../../Apps/ToDoMVC/ToDoMVC.md) **fails**  

| Status     | Count |
|------------|-------|
| Failed     | 1     |
| Successful | 14    |
| Empty      | 0     |
| Not Run    | 0     |


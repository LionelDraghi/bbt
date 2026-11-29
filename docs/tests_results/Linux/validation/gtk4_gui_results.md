
# Document: [ToDoMVC.md](../../../../Apps/ToDoMVC/ToDoMVC.md)  
  ## Feature: Adding a task  
   ### Scenario: [the creation line is ready for a new task](../../../../Apps/ToDoMVC/ToDoMVC.md): 
   - OK : Given there is no file `todos.state`  
   - OK : Then a window appears  
   - OK : And there is a textbox named `New task`  
   - OK : And there is a button named `Create`  
   - OK : And the `Show Done List` checkbox is checked  
   - OK : And there is a list named `To do`  
   - OK : And the `To do` list is empty  
   - OK : And there is a list named `Done`  
   - OK : And the `Done` list is empty  
   - [X] scenario   [the creation line is ready for a new task](../../../../Apps/ToDoMVC/ToDoMVC.md) pass  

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
   - OK : A
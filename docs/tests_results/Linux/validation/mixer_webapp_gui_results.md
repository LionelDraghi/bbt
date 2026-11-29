
# Document: [Mixer.md](../../../../Apps/Mixer/Mixer.md)  
  ## Feature: Applying the levels  
   ### Scenario: [the mixer starts with its controls](../../../../Apps/Mixer/Mixer.md): 
   - OK : Given there is no file `mixer.state`  
   - OK : Then a window appears  
   - OK : And there is a region named `Bass` [G015]  
   - OK : And there is a region named `Treble` [G015]  
   - OK : And the `Bass` region contains the `Volume` slider [G015]  
   - OK : And the `Bass` region contains the `Level` spinbutton [G015]  
   - OK : And the `Treble` region contains the `Volume` slider [G015]  
   - OK : And the `Treble` region contains the `Level` spinbutton [G015]  
   - OK : And there is a listbox named `Presets` [G015]  
   - OK : And the `Flat` option is selected [G045]  
   - OK : And the `Volume` slider in the `Bass` region contains `5` [G080]  
   - OK : And the `Volume` slider in the `Treble` region contains `5`  
   - OK : And the `Level` spinbutton in the `Bass` region contains `5` [G080]  
   - OK : And the `Level` spinbutton in the `Treble` region contains `5`  
   - OK : And there is a button named `Apply` [G015]  
   - [X] scenario   [the mixer starts with its controls](../../../../Apps/Mixer/Mixer.md) pass  

   ### Scenario: [applying asks for a confirmation](../../../../Apps/Mixer/Mixer.md): 
   - OK : When I press the `Apply` button [G020]  
   - OK : Then there is a dialog named `Confirm` [G015]  
   - OK : When I press the `Cancel` button [G020]  
   - OK : Then there is no more a dialog named `Confirm` [G015]  
   - [X] scenario   [applying asks for a confirmation](../../../../Apps/Mixer/Mixer.md) pass  

   ### Scenario: [Preset levels](../../../../Apps/Mixer/Mixer.md): 
   - OK : When I select the `Loud` option [G020]  
   - OK : Then the `Volume` slider contains `10` [G080]  
   - OK : And the `Level` spinbutton contains `10` [G080]  
   - OK : And the `Loud` option is selected [G045]  
   - OK : And the `Flat` option is not selected [G045]  
   - OK : And the `Vocal` option is not selected [G045]  
   - OK : When I select the `Vocal` option [G020]  
   - OK : Then the `Volume` slider in the `Bass` region contains `3` [G080]  
   - OK : And the `Volume` slider in the `Treble` region contains `8` [G080]  
   - OK : And the `Level` spinbutton in the `Bass` region contains `3` [G080]  
   - OK : And the `Level` spinbutton in the `Treble` region contains `8` [G080]  
   - OK : And the `Vocal` option is selected [G045]  
   - OK : And the `Loud` option is not selected [G045]  
   - OK : And the `Flat` option is not selected [G045]  
   - [X] scenario   [Preset levels](../../../../Apps/Mixer/Mixer.md) pass  

   ### Scenario: [setting one volume with the slider](../../../../Apps/Mixer/Mixer.md): 
   - OK : When I set the `Volume` slider in the `Bass` region to `7` [G085]  
   - OK : Then the `Level` spinbutton in the `Bass` region contains `7`  
   - OK : And the `Volume` slider in the `Treble` region still contains `8`  
   - [X] scenario   [setting one volume with the slider](../../../../Apps/Mixer/Mixer.md) pass  

   ### Scenario: [the level updates with the spinbutton](../../../../Apps/Mixer/Mixer.md): 
   - OK : When I increment the `Level` spinbutton in the `Bass` region [G090]  
   - OK : Then the `Volume` slider in the `Bass` region contains `8`  
   - OK : When I decrement the `Level` spinbutton in the `Bass` region [G090]  
   - OK : Then the `Volume` slider in the `Bass` region contains `7`  
   - [X] scenario   [the level updates with the spinbutton](../../../../Apps/Mixer/Mixer.md) pass  


## Summary : **Success**, 5 scenarios OK

| Status     | Count |
|------------|-------|
| Failed     | 0     |
| Successful | 5     |
| Empty      | 0     |
| Not Run    | 0     |


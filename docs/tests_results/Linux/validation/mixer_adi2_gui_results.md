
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
   - **NOK** : And there is a listbox named `Presets` [G015] (../Mixer.md:194:)  
../Mixer.md:194: Error: no listbox named "Presets"
   - [ ] scenario   [the mixer starts with its controls](../../../../Apps/Mixer/Mixer.md) **fails**  


## Summary : **Fail**
   - [ ] scenario   [the mixer starts with its controls](../../../../Apps/Mixer/Mixer.md) **fails**  

| Status     | Count |
|------------|-------|
| Failed     | 1     |
| Successful | 0     |
| Empty      | 0     |
| Not Run    | 4     |


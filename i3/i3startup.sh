#!/bin/bash

current_hour=$(date +"%H")

# i3-msg "workspace 5; exec xdg-open ~/Desktop/AI_Systems_Engineering_Roadmap_Aligned_Checklist.pdf "
# i3-msg "workspace 4; exec xdg-open ~/Desktop/AI_Systems_Engineer_Roadmap.pdf "
i3-msg "workspace 3; exec firefox"
# i3-msg "workspace 3; exec firefox https://platform.claude.com/docs/en/home"
# i3-msg "workspace 1; exec xdg-open ~/Downloads/Books/AI/AI_System_Engineer/Chip\ Huyen\ -\ AI\ Engineering_\ Building\ Applications\ with\ Foundation\ Models-O\'Reilly\ Media\ \(2025\).pdf "
# emacs ~/Desktop/practice/AI_System_Engineer/

# if [[ $current_hour -ge 6 && $current_hour -lt 12 ]]; then
#     # Replace this with your actual i3 command
#     i3-msg "workspace 3; exec firefox"
#     i3-msg "workspace 1; exec xdg-open ~/Downloads/Books/Programming/Rust/print.html.pdf "
#     emacs
# elif [[ $current_hour -ge 12 && $current_hour -lt 20 ]]; then
#     # Replace this with your actual i3 command
#     i3-msg "workspace 1; exec xdg-open ~/Downloads/Books/Code_Optimization/The\ Art\ of\ Writing\ Efficient\ Programs.pdf "
#     i3-msg "workspace 3; exec firefox"
#     emacs
# elif [[ $current_hour -ge 20 && $current_hour -lt 24 || $current_hour -ge 0 && $current_hour -lt 6 ]]; then
#     # Replace this with your actual i3 command
#     i3-msg "workspace 3; exec firefox"
#     i3-msg "workspace 1; exec xdg-open ~/Downloads/Books/AI/modern/Artificial\ Intelligence_Modern\ approch.pdf "
#     emacs
# fi

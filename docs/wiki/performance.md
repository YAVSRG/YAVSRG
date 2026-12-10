---
title: Smoothness & Latency
folder: Performance
---
# Common problems and how to improve them

This page aims to explain what settings Interlude provides for performance and how they work, so you can decide what works best on your hardware.

You can see some information about performance and frame times by pressing `F3` ingame.  
`F4` hides/shows the frame time graph, since the graph lowers your FPS :)  

*Frames* refer to each single image that gets sent to your screen, and you usually want at least 60 frames per second (FPS) for smooth motion.

### Frame drops
Are when the game misses a frame.
When this happens, you will see the notes stay still and then jump further along the screen.

If this is happening, setting the frame cap to Smart or to a lower value may help.
You can reduce help further by minimising background windows and not running anything else intense (like another game) in the background.

### Low frame rate
Is when the game is consistently running at too low of an FPS to look smooth.

Like with frame drops, setting the frame cap to Smart or to a lower value may help.
Most computers running Interlude can easily produce at least 10x as many frames per second as needed for the screen, so if this is happening to you, check if the game is actually using your GPU and that your drivers are up to date!

### Jitter / frame pacing issues
is when although enough frames are being shown per second, the information shown in each frame is not the same time interval apart.  
This results in notes jittering/not moving smoothly as they might move slightly further in one frame, then slightly less far in the next.  

If you are having this issue, **try turning on the Anti-Jitter setting in Options > System > Performance & Framerate**.
The anti-jitter algorithm predicts when each frame will actually be displayed on your monitor, and makes visual adjustments to match as accurately as possible.

### Visual latency
Is the time delay between the game and what is actually displayed on your screen.
For example if you are using vsync or not in fullscreen, this can add 1 frame of delay to what you see on your screen (16.6ms on 60fps).
In some games the delay from vsync and being in windowed mode can stack, but not normally in Interlude.

Playing in fullscreen mode will give you the lowest visual latency, but can cause screen tearing.

> Visual latency is not necessarily a big problem unless it is so high that the game feels "off"
> You can compensate for visual latency by changing your visual offset, and once corrected it can be unnoticable.

> Visual latency is not the same thing as input latency, where there is a delay in the game responding to inputs.
> If you are experiencing significant **input latency**, please report this as a bug!

### Screen tearing
Is when in fullscreen mode, a new frame arrives while the old frame was rendering.
This results in the top part of your monitor showing an older frame, while the bottom of your monitor shows a newer frame.
This visual effect is called a "tear line" where notes crossing this line appear to have a seam/look strange.

Under Options > System > Performance & Framerate, there is a slider you can adjust to try and move the tear line to somewhere you can't see it, like the top/bottom edge of your monitor.
Playing in windowed mode will prevent screen tearing entirely, but can increase your visual latency.

# Keyboard input

Keyboards send updates to your computer at a certain number of updates per second, called the **polling rate**.

Ideally your keyboard should poll at 1000hz which means a keypress has between 0 and 1ms latency from keyboard to computer.
Many keyboards poll at 125hz which means inputs can have up to 8ms delay!
You should check what polling rate your keyboard uses, and if there is a setting to increate it 1000hz for the best experience.

> Interlude polls your keyboard inputs 2000 times per second, exactly 0.5ms apart, in a background thread
> This means your FPS does not affect how keyboard input works in Interlude.

[This video](https://www.youtube.com/watch?v=heZVmr9fyng) has some good info on the topic, including how to tell if you're on 125hz.

Often players will report render settings as causing "input lag" or "input latency", but this is not to do with your keyboard or how the game registers inputs.  
Normally, what is actually happening is **visual latency** from displaying frames that were rendered a few milliseconds ago - Your monitor is not yet showing the effect your keyboard input had!

# Streaming or recording the game

A common choice for streaming/recording is [OBS](https://obsproject.com/), so some advice is targeted directly at it.

OBS captures frames directly from the game so it doesn't see the exact same thing the monitor sees.  
Because of this and how the game tries to sync with your monitor, you may see stuttering or glitching in your recorded video that you don't see on your monitor.

What seems to work best (but you don't need to do everything in this list):
- Smart frame limit, (a fixed frame cap may work better in some cases)
- Borderless windowed or Borderless fullscreen mode
- In OBS, use a 'Display Capture' instead of a 'Game Capture'
- In OBS, right-click on the stream preview and *disable it*
- Minimise the OBS window when recording and record using a hotkey
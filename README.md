![alt text](https://github.com/WebFritzi/GUI64/blob/main/GUI64ex.png)

# GUI64 2.4
GUI64 is a graphical user interface (GUI) for the Commodore 64, ready to use immediately after startup. It comes in two designs: one is Windows-like, the other Mac-like. With GUI64 you can do the following:
* run programs and games with a simple double click and see the loading progress. A fastloader is installed.
* manage files by cutting, copying, pasting, deleting, and renaming them
* format and rename disks
* view files in text and hex mode
* SD2IEC: all of the above + browse partitions, folders, and create disk images and folders
* Ultimate: browse Ultimate content and mount images
* Load and execute GUI64 apps

For detailed information on GUI64, check out the [C64-Wiki page](https://www.c64-wiki.com/wiki/GUI64) or my [YouTube playlist](https://www.youtube.com/watch?v=iCAIbygV_Ac&list=PL0MXvn2FofiZXY7OWdk8VMvzWTT8VbzW2) on the development process of GUI64.

**Control:**<br>
Mouse in Port #1 (mouse wheel support with adapter Micromys)<br>
Joystick in Port #2 (right click with Commodore key + fire)

## Apps
Since GUI64 2.1, it is possible for programmers to develop apps for GUI64. An app is a `PRG` binary named "<appname>.gui". To build an app, programmers should include the file `gui64.inc.asm` in their code. This file, along with demo apps and an API reference document, can be found in the [Apps](https://github.com/WebFritzi/GUI64/tree/main/Apps) folder. For more apps, check out [Guido Bonerz' GitHub page](https://github.com/guidobonerz/gui64_apps).

## Fastloader
The built-in fastloader is a variant of Krill's loader. It loads 150 blocks-sized files in under 15 seconds and is used for loading and running programs and games through GUI64, for loading apps, and copying files. Note that fast loading is suppressed if a non-Commodore device, such as an SD2IEC, is attached to the serial port or if the Ultimate's SoftIEC is active. In this case, the usual kernal routines are used for loading. This fallback mode is JiffyDOS-compatible.

## Time
The current time is displayed either if the host is an Ultimate (with Command Interface enabled) or if there is a working [WiC64](https://www.wic64.net/web/) attached to the user port. Otherwise, the clock is set to "00:00".

## Ultimate Users
Ultimate users [_1541 Ultimate II(+L)_, _Ultimate 64(EI/II)_, and _C64 Ultimate_, each with the **Ultimate's Command Interface enabled**] can browse content on SD-card or USB devices attached to their Ultimates and mount images right in GUI64. Moreover, they benefit from automatic saving of their settings (colors, desktop pattern, icon positions, device numbers) in the Ultimate's `Flash` folder, along with an accurate time display.

## Binaries
Since version 2.3, GUI64 only comes as a cartridge image (crt). This allows you to enjoy GUI64 right after switching on your computer.

## Code
GUI64 was developed in 6502 assembly code (ACME syntax) with the [VS64](https://marketplace.visualstudio.com/items?itemName=rosc.vs64) extension in Visual Studio Code.

## Possible features in future versions
* Selection of multiple files in file browser

## Thank You
A huge THANK YOU to all the users on https://www.Forum64.de who have supported me in bringing this project to life. I'm truly grateful for their help. I would also like to thank [rh70](https://www.forum64.de/wcf/index.php?user/20464-rh70/) from Forum64 for providing the code that grabs the time from the WIC64. Credits go to Gunnar Ruthenberg aka Krill, who developed Krill's loader and made it available to the public.

## Update Log (since v1.97)
### Version 2.4
* Ultimate: Icon positions and device numbers are saved upon changing them
* SD2IEC/SoftIEC (Ultimate): Partition support
* SD2IEC/SoftIEC (Ultimate): Copy files from and to arbitrary locations on the same device
* Copying: extended fast loading
* Moved several routines into cartridge ROM
### Version 2.3
* Fastloader added (a variant of Krill's loader)
* Bug fixes
### Version 2.2
* Shadow added to top window in MAC design
* Extended API significantly
* Several bug fixes
### Version 2.1
* Significant memory savings through code optimization
* Long clicks in scrollbars and updown controls
* Improved keyboard performance
* New memory map
* Application Programming Interface added
### Version 2.0
* WIC64: Grabs current time
* Ultimate, SD2IEC, and disks: double click txt files to view them
### Version 1.98
* Ultimate: A new desktop icon has been added
* Ultimate: A browser window has been added
* Ultimate: A new CBM menu entry "Reboot" has been added
### Version 1.97
* Improved joystick performance: joystick acceleration
* Ultimate: clock has access
* Ultimate: settings are saved in `Flash` folder
* Draggable icons
* Internally: joint 2 projects for Win and Mac version to one single project

Minerva4Q68
===========

Description
-----------

A port of the Minerva operating system for the Q68 (Sinclair QL clone) and compatibles, such as QIMSI Gold and Qzero.

The Minerva operating system was originally designed as a replacement ROM operating system for the Sinclair QL computer, currently licenced under GPLv3. This port is aimed at the Q68, an FPGA-based replacement board for the QL. It is not intended as a replacement for the SMSQ/E OS supplied with the Q68, as SMSQ/E is far more extensive and better suited to support the Q68 hardware than the 48K ROM-based Minerva. We just provide this port to demonstrate the Q68's ability to run 'oldskool' ROM images, give Q68 users the Minerva look and feel, and maybe provide an opportunity to run badly written software that doesn't run on SMSQ/E (but chances are big that this software won't run on Minerva either).

In the following text, 'Q68' also includes recent Q68-compatible hardware developments. This Minerva release has been successfully tested with QIMSI Gold and Qzero. 

The current Minerva build is based on v1.98, with a few modifications to run successfully on the Q68.

BUILDING:
---------

The complete ROM image and drivers are ready-built, see INSTALLATION below for instructions how to install it. However, if you want to rebuild Minerva and/or the extrarom drivers, you will need the following:

- a QDOS or (preferrably) SMSQ/E system on suitable hardware. A bare QL with 128K RAM and floppies won't do, you will need several megabytes of storage to assemble and link the system together. The Q68 itself has enough storage but you will need some patience. Use QPC2 or another emulator if you want more speed.
- The QMAC and QLINK macro-assembler and linker. You can download them from https://sinclairql.net/djw/asm/index.html. These are enhanced versions of the GST Macro Assembler and linker, now freeware for non-commercial purposes. As an alternative for QLINK, you may also use the Qjump linker from SMSQ/E's source.
- The QMake program, also available from the download link mentioned above. This program requires the Pointer Environment (already included in SMSQ/E) and the QMenu extension (https://sinclairql.net/djw/tk/qmenu805.zip) installed.
- The Make.bas SBASIC program in this repository for easy building.

You might need to do some configuration on the QMAC, QLINK, and QMake programs using the menuconfig program to get the device and directory path right. The original build used 'win1_' as base device for the whole repository, which was hardcoded in all .asm and cct files. I have stripped the base device from all 'include' directives in the .asm files, which should simplify building on any platform provided that you set the default data directory (DATA_USE statement) correctly.

Unfortunately, the cct files in each subdirectory of the M_ directory which contain the names of the individual files to be assembled and concatenated to 'lib' files must contain the full path to all '_rel' files, including the base device. Currently, this base device is set to 'dos7_' as I use QPC2 for building on a Windows file system. If you want to build on a different device, you will have to change the device name in all cct files, or rename your device to 'dos'.

Note that it is not recommended to use a QDOS/SMSQE subdirectory as base directory, as some utilities (notably make_clean) might fail when traversing the subdirectories. It is best to either point the DOS7_ device to the base (Windows) directory of the repository, or use a separate virtual WIN drive for the repository so you can use 'WINx_' as base directory.

Using the Make.bas program
--------------------------

LRUN the program first (this will set some variables right and display the usage screen). The program contains some procedures which can be invoked separately to build parts of the package, or simply enter 'Make' to build the complete package.

- make_minerva: This builds the 48K Minerva ROM (no drivers ROM)
- make_extrarom: This builds the drivers ROM
- make_rom: This builds the complete system (Minerva, drivers ROM and any additional extension ROMs named xc000_rom or x14000_rom) and places the result as Q68_ROM.SYS in the base directory. 
- make_lrespr: As make_rom, but generates a Min4Q68_rext file which can be loaded into the Q68 using the LRESPR command.
- make: build all of the above
- make_clean: Cleanup all generated '_REL' and 'LIB' files (not the Q68_ROM.SYS or Min4Q68_rext file). It creates a log file in ram1_make_log.

The mincf configuration file
----------------------------

This text file in the M_ subdirectory is used to configure certain hardware features of Minerva while building. It's currently configured for the Q68, but may be changed to build a generic Minerva ROM by setting the variable realQL to 1 and q68 to 0. After editing this file, you MUST rebuild the entire Minerva ROM by issueing a 'make_clean'.

INSTALLATION:
-------------

The Q68_ROM.SYS file should be copied to the root directory of a FAT32-formatted SDHC card. The Q68 will then load this image and boot into the Minerva operating system.

The 80K ROM images contain the Minerva operating system, a keyboard driver for US, UK and DE (German) keyboard layouts, and a SDHC card driver. Note that in the current build the MDV driver is still present but disabled since there is no MDV hardware in the Q68.

The keyboard language may be set using the KBTABLE command, which has the telephone country code as parameter. Currently, the supported codes are US (1), UK (44), and German (49). The default is US; you may change this by configuring the Q68_ROM.SYS file (see CONFIGURATION section below).

By default, the devices win1_ and win2_ will be mapped to container files QLWA.WIN on SDHC drives 1 and 2 respectively. If present, the devices qub1_ and qub2_ will be mapped to Qubide container files QL_BDI.BIN on SDHC drives 1 and 2 respectively. This can be changed by configuring the Q68_ROM.SYS file (see below).

By combining the keyboard and SD-card driver, the size of the ROM image has been reduced from 96K to 80K. The remaining 16K may be used to add another 16K extension ROM image, e.g. Toolkit II. This additional extension ROM will be placed at location $14000, after the Q68_ROM.SYS image. To build a complete 96K image, the extension ROM should be placed in the build directory under the name x14000_rom and a 'make_rom' or 'make_lrespr' done (see BUILDING). Alternatively, the Q68_ROM.SYS image may be extended by issuing the following commands in an emulated QDOS or SMSQ/E environment:
~~~
base=RESPR(96*1024)
LBYTES Q68_ROM.SYS,base
LBYTES extension_rom_image,base+80*1024
RENAME Q68_ROM.SYS,Q68_ROM.ORG
SBYTES Q68_ROM.SYS,base,96*1024
~~~
and then the Q68_ROM.SYS file must be copied to a FAT32-formatted SDHC card. Please note that the Q68 requires the files on this card to lie in *contiguous* sectors, so if there are already any files on the card it's strongly recommended to save these, then reformat the card, and then write all files back at once.

If you have extension ROMs that insist on being placed in the $C000 slot, you may include them by placing the image in the build directory under the name xc000_rom. The keyboard and SD-card driver images will then be relocated to the $10000-$17FFF area and linked in after the xc000_rom extension. Note that you may include an extension ROM either at $C000 or $14000, but not at both locations as the total size of Minerva plus Q68 drivers plus extension ROM is limited to 96K!

As an alternative to loading the ROM image at startup, we now provide a boot loader which allows the Minerva system to be loaded from within a running SMSQ/E system. This avoids the need to use a separate FAT32-formatted SDHC card, and allows you to boot Minerva with a single LRESPR command. The boot loader Min4Q68ldr.bin is just 32 bytes and must be followed by the Q68_ROM.SYS image itself. Using 'make lrespr' after building the Q68_ROM.SYS image will create a Min4Q68_rext file which may be copied to a QDOS WIN container. Alternatively, you may create this file from within a QDOS-compatible system itself by issuing the following commands:
~~~
size=96*1024+32
base=RESPR(size)
LBYTES Min4Q68ldr.bin,base
LBYTES Q68_ROM.SYS,base+32
SBYTES Min4Q68_rext,base,size
~~~
CONFIGURATION:
--------------

The devices win1_ to win8_ and qub1_ to qub8_ can be configured to be mapped to any \*.WIN (QLWA format) or \*.BIN (Qubide format) container file by using the CONFIG or MENUCONFIG program on the Q68_ROM.SYS file. You MUST use a V2 capable version of these programs. Suitable CONFIG programs can be found on https://sinclairql.net/djw/config/index.html. 

In addition, the following items can be configured as well:
  - Default keyboard language code. Currently accepts 1 (US), 44 (UK), and 49 (DE).
  - Enable second serial port. Default is enabled, disabling it disables the SER2 device.
  - Default size of transmit and receive buffers for SER1 and SER2. These can be changed at runtime using the SER_BUFF command.
  - Use fast memory for SER driver. Enabling this places the most time-critical routines of the serial driver into the 12K fast memory area. Note that the serial throughput gained by this is very marginal and only noticable when using QIMSI Gold's USB serial port at very high speeds. In other cases, disabling this will have no negative effect and saves a few hundred bytes of Fast Memory.

HIGH RESOLUTION MODE 1024x768x4
-------------------------------

From v1.4 onwards, the Q68's 1024x768x4 mode is supported.

The 1024x768x4 mode is implemented using the DISP_MODE command with a subset of the SMSQ/E version. Currently, modes 0 (256x256x8), 1 (512x256x4), and 4 (1024x768x4) are supported. Implementing the full range, including 65536-colour modes, would require a total rewrite of the screen drivers, including implementation of the GD2 colour schemes, which is far beyond the scope of this project and already available within SMSQ/E.

That said, it would be nice if the original QL's 8-colour mode could be made available at the higher resolutions offered by the Q68. Also, 1024x768 might be difficult to read on modern LCD-type monitors where the native resolution is not an exact multiple of 1024x768. I personally like the Q68's 512x384 mode which offers good readability (with better aspect ratio than 512x256!) at reasonable speed, with the possibility for more than the boring old 4 colours. So this remains an item on my to-do list...

Note that Minerva's dual screen feature is not supported in 1024x768 mode, and trying to switch to DISP_MODE 4 with dual screen enabled will produce a 'not complete' error. Please reboot first with dual screen disabled.

If you use the Pointer Interface in 1024x768 mode, then some caution is required. The ptr_gen program needs to be patched to support the extended screen size and different screen buffer address. Thus, you must load it with some code like this (Toolkit II extensions required):
~~~
200 DEFine PROCedure patch_ptr
210 LOCal a,p,s
220   a=RESPR(FLEN(\ptr_gen))
230   LBYTES ptr_gen,a
240   s=0: PRINT "Patching pointer interface...";
250   FOR p=a TO a+FLEN(\ptr_gen) STEP 2
260     IF PEEK_L(p)=32768 AND PEEK_W(p+4)=128 AND PEEK_W(p+6)=512 AND PEEK_W(p+8)=256 THEN
270       POKE_L p-4,HEX('fe800000'): POKE_L p,HEX('30000'): REMark buffer address and size
280       POKE_W p+4,256: POKE_W p+6,1024: POKE_W p+8,768: REMark line length, X size, Y size
290       s=1: EXIT p
300     END IF
310   END FOR p
320   IF s=1 THEN
330     PRINT "Success!": CALL a: LRESPR wman: LRESPR hot_rext
340   ELSE
350     PRINT "Failed!"
360   END IF
370 END DEFine patch_ptr
~~~
Note that you must switch to 1024x768 mode *BEFORE* activating the Pointer Interface. After this, you cannot switch back to the lower-resolution modes.

The functions SCR_BASE, SCR_LLEN, SCR_XLIM and SCR_YLIM return the base address, pixel line length in bytes, and X and Y limits of the current screen mode, like their SMSQ/E counterparts. In the current version, any parameters are ignored.

SERIAL PORT SUPPORT
-------------------

From v1.6 onwards, the serial port is supported using a new driver in the ROM image. As of v1.80, there is also support for a second SER port on hardware which supports it. Currently, only new QIMSI Gold boards with firmware v1.20 and higher support this USB serial port (see QIMSI manual for details)

It offers the following features:

- Configurable port name; default SER1 and SER2 but can be changed using the SER_USE command
- Alternative port names for transmit- and receive-only channels (STXx/SRXx), for use with SERnet
- Baud rate configurable from 1200 to 230400 bits per second (using normal BAUD command)
- Flow control using XON/XOFF protocol with optional data transparency (between two Q68s or Q68-compatibles)
- Configurable transmit- and receive buffers using SER_BUFF command

The serial port is much faster than the original QL's SER ports, but unfortunately lacks CTS/RTS lines so all flow control has to be done in software using XON/XOFF handshake. The original QDOS/Minerva driver has only fixed-size buffers of 81 bytes, which is not adequate for handling high speeds. SMSQ/E, by contrast, has buffers of configurable size, and by default uses dynamic-size transmit buffers which can grow to insane size (probably designed to send files in quick succession to a printer). Unfortunately, all current versions of SMSQ/E do not support the XON/XOFF protocol even though the driver accepts 'X' as option on channel opens or as parameter to the SER_FLOW command, so sending or receiving files from or to the Q68 at full speeds will more or less lead to data corruption. 

Reliable transfers are possible using SERnet (https://sinclairql.net/djw/tk/sernet.zip; please use v2.25 as v3 will not work with Minerva). When using default buffer size, it is not necessary to enable XON/XOFF flow control, so specifying SRX1I/STX1I as device name will be sufficient. Using SERnet, I was able to achieve througputs up to 8.5K bytes at 115200 bps, which is twice as fast as the original QLAN network.

In the following list of available commands, a port number *port* (an integer in the range 1 to 2) may be optionally specified. If omitted, (physical!) serial port 1 is assumed.

- SER_USE \[*port*\],*name*, where *name* should be a four-character device name. It main use is to substitute an existing SER port such as ser2 or ser3, so existing software using these names will be able use the port. In addition, the STX and SRX transmit-only and receive-only devices will have their last character modified as well, so entering SER_USE SER2 will change these names to STX2 and SRX2 respectively.

  - Note that *port* refers to the *physical* port number on the machine, which is *not* affected by using this command to re-assign device names or numbers!
  
  - When re-assigning the SERx device names to a SER device with different port number, care should be taken to avoid a name clash. You should therefore enter the commands as follows:
    - SER_USE 2,SER3: REMark rename SER2 to anything different
    - SER_USE 1,SER2: REMark port 1 now uses SER2 
    Alternatively, you can disable the SER2 device in the CONFIG section (see CONFIGURATION section above) if you don't use the second serial port.

- SER_FLOW \[*port*\],*flow* takes a one-letter parameter *flow* with value *I*, *H*, or *X*, where
  - *I*: stands for no flow-control (i.e. send at full speed, ignore XON/XOFFs sent by the remote)
  - *X*: use XON/XOFF flow control when sending and receiving. This is not transparent to the data; if your data contains either of these characters (11H and 13H) this will disrupt transfers. Only use it when sending plain text data.
  - *H*: Use XON/XOFF flow control but escape these characters in the data stream (using DLE, so XON will be sent as 10H followed by 'Q' and XOFF as 10H followed by 'S'). Using this technique, full 8-bit data transfers will be possible whilst still providing flow control (equivalent to using the *H* option with DTR/CTS handshake on the original QL's SER ports). This is an implementation-specific extension to the protocol and will currently only work between two Q68s or compatibles using the SER driver.
  - Note that these options may also be specified when opening a channel to the port; e.g. OPEN#3,ser1x will open the serial port and use XON/XOFF flow control.
  
- SER_BUFF \[*port*\],*txbuffer*,*rxbuffer* sets the size of the transmit buffer and (optionally) the receive buffer. This allows you to configure the transmit and receive buffers, like SMSQ/E's SER_BUFF command. Its behaviour is somewhat different in that the default sizes are 16384 bytes for the receive buffer and 1024 bytes for the transmit buffer, and that dynamic-sized transmit buffers are not possible (they will usually fail when flow control has to be asserted, e.g. with Zmodem transfers).

  - A special case is when *txbuffer* and *rxbuffer* are both set to zero. In that case, *no* software buffering will take place between the physical port and the logical device, and it will rely purely on hardware buffering. This may be useful for QIMSI Gold's USB serial port (by default, this is named SER2) to optimise throughput, since this port already provides for hardware buffers. For this reason, port 2 has the default transmit and receive buffers set to 0 (i.e. no software buffers). It may be changed by entering the command SER_BUFF 2,*txbuffer*,*rxbuffer*. It is *not* recommended to set the buffers of port 1 to zero, since this uses a regular UART and using no buffers will usually lead to poor performance.
  
  - Note that changing the buffer sizes is only possible when no channels are open to the serial port, and any subsequent OPENs to the same port will use the new values. The default sizes may be configured (see CONFIGURATION section).

  - Note also that setting SER_BUFF 0,0 on a port will disable any XON/XOFF flow control, since this relies on software buffers.

- SER_ROOM \[*port*\],*threshold* sets the receive buffer's threshold for asserting flow control. When the receive buffer has been filled up to the point where there are less than *threshold* bytes free, a XOFF is sent to the remote. This threshold is also affected by SER_BUFF, which sets it to 1/4th of the receive buffer size. When the receive buffer has been emptied for 75 percent of its size, a XON character will be sent to the remote.

- SER_CLEAR \[*port*\] clears both input and output buffers.

- The BAUD command has been extended to allow for an optional port number, i.e. BAUD \[*port*\],*speed*. At the moment, there is no need to specify the baud rate for QIMSI Gold's second USB serial port, since this automatically uses the highest possible rate and ignores the rate set.

Current issues:
---------------

- The maximum amount of RAM supported is limited to 16MB, as the slave block system's structure currently prevents supporting more RAM. If you can do with less, I even recommend to cut RAM to a lower value using CALL 390,<RAMTOP value in bytes> to limit the size of the slave block table and speed up file access (see Minerva manual for more CALL 390 boot-time options). 
- Note that you can still use RAM above 16MB for loading extension ROM images since Minerva scans areas above RAMTOP for the 'magic number' $4AFB0001 in 16K increments. E.g. you can load a ROM image of Toolkit II using LBYTES tk2_rom,16777216 and reboot Minerva using CTRL-ALT-SHIFT-TAB (or CALL 390,16777217), which links in the extension ROMs.
- The SD-card driver requires a CARD_INIT 2 command to use the SD card in slot 2; other SD-card related commands are presently not implemented.
- The QLNET and Ethernet interfaces are supported using external utilities, see https://sinclairql.net/djw/q68/index.html for more information.
- Please use the Issues section to report any problems, stating as much information as possible (including the firmware version, which can be read from the Q68's initial boot screen; temporary removal of the SD card will give you enough time to read it).

Contributors:
-------------

- Minerva operating system by Laurence Reeves;
- Keyboard driver: Richard Zidlicky, Jan Bredenbeek
- Mouse driver: Peter Graf
- SDHC device driver: Peter Graf, Wolfgang Lenerz, Marcel Kilgus, Mark Swift
- Serial driver: Jan Bredenbeek, Steve Jennen
- HISTORY device: Marcel Kilgus, backported from SMSQ/E by Jan Bredenbeek

Version history:
----------------
- 31 December 2026: v1.83 released
  - SER driver v1.13 with optimisations by Steve Jennen. Up to 800KB/s throughput on remote SNL drives.
- 25 December 2026: v1.82 (test version, not on GitHub)
  - Replaced SDHC driver with new QLSD driver from Mark Swift (https://github.com/execriez/QLSD-driver)
- 23 August 2026: v1.81 released
  - Fix: Executing commands like NEW, LOAD, and LRUN in DISP_MODE 4 caused display corruption.
  - The MT.DMODE trap can now be used to set or read Q68 display modes. To distinguish from legacy QL modes 4 or 8, D1.L should contain $513638xx ('Q68' << 8 + xx), where xx stands for the Q68 display mode (0 to 7), or $FF to read the display mode. In case of a 'read mode' call, D1.B returns the Q68 display mode in bits 0-7 and bits 8-31 are preserved. Note that Q68 display modes 0 and 1 correspond to QL modes 8 and 4, respectively.
  - Any MT.DMODE calls with anything other than 'Q68' in bits 8-31 of D1 are treated as legacy MT.DMODE calls. When the Q68 is in high-resolution (1024x768) mode, calling MT.DMODE will have no effect and always returns 0 in D1 for compatibility.
  - Optimised serial port handling at high speeds.
- 06 January 2026: v1.80 released
  - Added support for second USB serial port, currently only supported by QIMSI Gold versions with firmware v1.20 or higher. Syntax of SER_xxx commands amended to allow for an optional port number.
  - MACHINE now returns correct machine number for non-Q68 devices (Q68=18, Qzero=19, QIMSI Gold=21).
  - KBD_TABLE is now synonymous to KBTABLE for compatibility with SMSQ/E.
  - CONFIG section added. See CONFIGURATION section above for details.
  - Updated weblinks of QL resources to https://www.sinclairql.net/djw/
- 11 August 2025:
  - Released Minerva version 1.98j3 and 1G98j3. Fixed boot from mdv1_ and removed 68020+ boot code patch as the Super Gold Card already patches it.
- 08 August 2025: v1.71 released
  - Fixed a bug in Minerva causing incorrect allocation of sx_\* extended system variables. Minerva version bumped to 1.98j2 and 1.98q2
  - Introduced German language standalone Minerva version 1G98j2, for use with German keyboards. Note that the Q68 version is English only, but the keyboard layout can be selected using the command KBTABLE n, where n=1 for US keyboards, 44 for UK keyboards and 49 for German keyboard layouts.
- 01 August 2025: v1.70 released
  - Added command history using HISTORY device! You can now use the arrow up/down keys to browse through the command history, just like in SMSQ/E. Also, the HISTORY device has been backported from SMSQ/E so it's now also available in Minerva. Note that you can still use the AUTO command as before to enter auto-numbered lines and browse through them, in case you don't have the much more advanced Toolkit II's ED full-screen editor available.
  - Since the new command history feature might also be of interest for Minerva users on non-Q68 platforms, a standalone 48K ROM image is now also available for use in emulators  or even real QL hardware. This doesn't incorporate the HISTORY device, which has to be LRESPR'ed separately for command history to work. Also, the I2C support for Minerva MKII has been removed to make room for the command history code.
  - To distinguish this Minerva build from other builds, a new subversion has been added. I'm following the convention introduced by Marcel Kilgus. VER$(-2) and MT.INF still return "1.98" for compatibility reasons, but the subversion may be read from the previously unused extended system variable at offset $4A (i.e. PEEK_W(!124!74)). The new subversion will be 'j1' for the standalone build and 'q1' for the Q68 build. (Note that this system variable has actually 4 bytes, so the extra 2 bytes at $4C may be used in the future if I might run out of single digits!)
  - Fixed a bug in the startup code which caused the Supervisor Stack Pointer to have an incorrect value on 68020+ processors (not applicable to Q68 platforms).
  - Updated outdated links in this README file
- 25 February 2024: v1.65 released
  - Removed external interrupt handler for keyboard. The HOTKEY system didn't work with it because it uses a polled task to monitor the keyboard queue. This task should be called after the task that scans the keyboard, without any intervening tasks or jobs that may use keyboard input. This can only be guaranteed when using a polled task for keyboard scan.
- 04 February 2024: v1.64 released
  - Implemented proper Q68 reset using magic word in CALL 390
  - Reverted Q68 mode 33 test in sd_entry if not configured in mincf
  - Fix: Choosing 128K (shift-F1/F2) and/or dual screen (F3/F4) on boot caused incorrect RAMTOP of 28MB, leading to crashes.
- 05 January 2024: v1.63 released
  - fixed bug in SD_FILL trap (BLOCK command) which would crash in DISP_MODE 4
- 01 January 2024: v1.62 released
  - Enter supervisor + interrupts off when probing hardware for keyboard interrupt and linking in interrupt routines
- 31 December 2023: v1.61 released
  - Register A0 now properly preserved on initialisation; avoid issues with F1/F2 startup prompt
- 28 December 2023: v1.6 released. 
  - Added serial port support (see above)
  - Q68 hardware is now properly reset when loading using LRESPR
  - Added SLUG command (SLUG 0 is maximum speed, SLUG 255 slows down to a crawl)
  - KEYROW emulation improved and now works even if interrupts are disabled, as many games do.
- 5 November 2023: Added mouse support via external driver from Peter Graf (see mouse subdirectory)
- 2 August 2023: extrarom v1.5 released. Included ALFM and FREE_FM keywords (allocate fast memory, see Q68 manual). Building environment moved from Linux to SMSQ/E. Credits added for the SDHC driver to Peter Graf.
- 9 July 2023: v1.4 released. Implemented 1024x768x4 mode (beta)
- 29 June 2023: v1.3 released. Support for external interrupts on all Q68 firmware versions, support for keyboard interrupt on newer firmware versions, one language version now for all three keyboard layouts.
- June 2021: Combined keyboard and SD-card drivers in one single ROM image, leaving 16K available for other extension ROMs. Patched SD-card driver for stale TRAP #14 instruction left over (from debugging?)
- May 2019: Patch included for LBYTES bug over network (contributed by Marcel Kilgus)
- April 2019: improved keyboard driver, now only compatible with Minerva
- May 2018: support for US and UK keyboards, RAM test limited to 16MB to avoid problems with slave block system

        INTERACTER Non-standard PC Screen Mode Initialisation Files
        ===========================================================
            copyright Interactive Software Services 1989-1998

Contents :

1. Introduction
2. Supported Chipsets
3. SVGA Brand Names
4. More About VESA Support
5. Windows NT

#############################################################################

1. Introduction
   ~~~~~~~~~~~~

INTERACTER can use use various screen modes which are outside the range
of the classic IBM-defined video modes. Mainly, this means SVGA text and
graphics modes. INTERACTER will automatically identify and use the standard
IBM-defined modes. In all except the Salford version it will also automatically
identify available SVGA modes on a VESA-compatible display adapter. In this
case INTERACTER autmatically selects display type 13 ("VESA compatible SVGA").
For many users this provides all the screen mode support that is required,
without any special end-user configuration. However, there may be conditions
where the availability of SVGA modes needs to be specified explicitly, namely :

(1) A Salford-based version of INTERACTER is being used. Salford DBOS DOS
    extender does not work properly with SVGA modes on some types of video
    adapter when a program is running in a DOS session inside Windows. For
    this reason, automatic SVGA mode identification is disabled in the Salford
    version. However, if a Salford program is to be run outside Windows or
    DBOS is known to be compatible with the current SVGA card inside Windows,
    INTERACTER's "VESA compatible SVGA" display option (#13) can be forced.
    This requires that the video adapter BIOS be VESA compatible or that a
    VESA BIOS tsr be installed. Either, add the following line to the
    INTERACTER initialisation file :

        DISPLAY = 13

    or add the following line to AUTOEXEC.BAT :

        SET INTTERM=13

    Setting the display type to 13 tells INTERACTER that a VESA compatible
    SVGA is in use. The VESA BIOS will be automatically interrogated to
    identify all of the available SVGA text/graphics modes. These modes
    are numbered 256-268, as defined by the VESA standard.

(2) Operation via the VESA BIOS may not be suitable. There may be several
    reasons for this, such as :

    (a) The VESA BIOS may be badly written (true on some older cards)

    (b) The speed of graphics displayed via the VESA BIOS may be slightly
        slower than can be achieved via a chipset-specific method.

    (c) The current video card is not VESA compatible and a VESA BIOS tsr
        is not available.

    Under these conditions, SVGA screen mode avialbility can be identified
    by inserting MODE10, MODE11 and MODE12 keywords in the INTERACTER
    initialisation file. The INIT directory contains a selection of files
    each of which contains suitable initialisation file MODEnn entries for
    various combinations of video board and display monitor.

    If you have a suitable combination of monitor/adapter, entries from the
    appropriate file for your particular display should be added to your
    INTERACTER initialisation file (usually called INTERACT.INI) using a text
    editor (or word processor in ASCII mode).

    The supported non-standard screen modes are as follows 

      INTERACTER        Mode
      Mode Number       Type
      -----------       ----
          10            SVGA extended  16 colour   text   mode
          11            SVGA extended  16 colour graphics mode
          12            SVGA extended 256 colour graphics mode
 
Notes :
(a) The dimensions of modes 10-12 are definable as part of the MODE10, MODE11
    and MODE12 keywords. The default dimensions are 132x25, 800x600 and
    640x480 respectively.

(b) Resolutions higher than 640x480 require a multisync or Super-VGA type
    monitor. On some (but not all) boards, 132 column mode also requires
    such a monitor. Be sure to use a suitable monitor/adapter combination.

(d) The vast majority of MOUSE.COM drivers do not operate correctly in these
    non-standard modes. In particular, movement can be erratic and/or the
    mouse cursor is not maintained correctly (if at all). In this situation,
    INTERACTER can be instructed to work round these problems by adding a
    space-delimited C at the VERY END of the line which begins with the
    appropriate MODEnn keyword. e.g.

    Correct   :  mode11 = 84 0 0 0 5 800 600 (800x600x16 graphics) C
    Correct   :  mode11 = 84 0 0 0 5 800 600 C
    Incorrect :  mode11 = 84 0 0 0 5 800 600 C (800x600x16 graphics)

    [Note that display type 13 automatically implements the equivalent of
     a 'C' argument for all of modes 256-268, simply because experience
     has shown that very few mouse drivers are fit to use in SVGA modes.]

(e) WHATMODE.FOR in the \INT\DEMOS directory provides a useful installation
    and configuration test program. It lists the currently identified screen
    modes in a menu. Selecting a given mode displays a test screen in that
    mode. This helps to determine (a) that MODEnn settings are being correctly
    picked up from the initialisation file or that VESA auto-identification
    is working and (b) that the specified settings work correctly on the
    current display. Developers are *STRONGLY* encouraged to distribute an
    executable version of WHATMODE with their own software to simplify remote
    diagnostics/troubleshooting.

(f) The precise mode numbers used by particular video board manufacturers
    can sometimes vary. This is rare, but users may wish to check the
    documentation supplied with their video board before including the
    supplied example MODEnn entries in their INTERACTER initialisation file.

(g) Chipset-specific notes are included in some of the files listed below.

(h) A number of SVGA's support a generic 800x600x16 graphics mode
    (number 106 decimal/6A hex).  Whilst not universally available,
    it is a commonly implemented mode number. To enable the use of this
    mode (where available) the following initialisation file record can
    be used :

        MODE11 = 106 C

#############################################################################

2. Supported Chipsets
   ~~~~~~~~~~~~~~~~~~
The following table lists the supported SVGA chipsets, the corresponding
INTERACTER chipset number and the name of the file which contains sample
MODE10/MODE11/MODE12 initialisation file entries for that chipset :

Chipset Type                                   Chipset #    MODEnn file
------------                                   ---------    -----------
AcuMos AVGA . . . . . . . . . . . . . . . . . .   15        acumos.ini
Ahead A . . . . . . . . . . . . . . . . . . . .   17        aheada.ini
Ahead B . . . . . . . . . . . . . . . . . . . .   8         aheadb.ini
ATI x8800 . . . . . . . . . . . . . . . . . . .   5         ati.ini
Avance Logic ALG2xxx  . . . . . . . . . . . . .   21        avance.ini
Chips & Technologies 82c452/453 . . . . . . . .   7         chiptech.ini
Cirrus 540x-5424/62xx . . . . . . . . . . . . .   13        cirrus.ini
Cirrus 5426-545x  . . . . . . . . . . . . . . .   26        cirr5426.ini
Cirrus 64xx . . . . . . . . . . . . . . . . . .   20        cirrus64.ini
Everex  . . . . . . . . . . . . . . . . . . . .   4         everex.ini
Genoa 6x00 GVGA . . . . . . . . . . . . . . . .   10        genoa.ini
Hualon HM86304  . . . . . . . . . . . . . . . .   25        hualon.ini
Matrox MGA (use VESA BIOS)  . . . . . . . . . .   18        matrox.ini
MXIC MX860x0  . . . . . . . . . . . . . . . . .   23        mxic.ini
NCR 77C20/77C21/77C22E  . . . . . . . . . . . .   11        ncr.ini
Oak Technologies 037C/067/077 . . . . . . . . .   9         oak.ini
Oak Technologies 087  . . . . . . . . . . . . .   19        oak87.ini
Paradise (Western Digital)  . . . . . . . . . .   2         paradise.ini
Primus 2000 . . . . . . . . . . . . . . . . . .   14        primus.ini
RealTek 3106  . . . . . . . . . . . . . . . . .   16        realtek.ini
S3 86C911/924 (non-accelerated modes) . . . . .   12        s3.ini
Trident 8800/8900 . . . . . . . . . . . . . . .   6         trident.ini
Tseng Labs ET3000 . . . . . . . . . . . . . . .   0         tseng3.ini
Tseng Labs ET4000 . . . . . . . . . . . . . . .   1         tseng4.ini
Tseng Labs ET4000/W32 and ET6000  . . . . . . .   27        tsengw32.ini
UMC 85c408  . . . . . . . . . . . . . . . . . .   22        umc.ini
VESA BIOS (see 'More About VESA Support' below)   18        vesa.ini
Video 7 . . . . . . . . . . . . . . . . . . . .   3         video7.ini
Weitek W5x86  . . . . . . . . . . . . . . . . .   24        weitek.ini

For more information on initialisation files, see Appendix C of the INTERACTER
User Manual.

#############################################################################

3. SVGA Brand Names
   ~~~~~~~~~~~~~~~~
Many SVGA adapters have a brand-name which does not immediately identify the
chipset on which the board is based. Here is a list of some known board
types, the chipset used and the appropriate INTERACTER chipset number :

   Board Name                    Chipset           Number
   ----------                    -------           ------
   2-the-Max Cheetah             Cirrus 542x         13
   Actix Graphics Engine         S3                  12
   ATI VGAStereo FX              ATI 28800            5
   ATI VGA Wonder XL             ATI 28800            5
   ATI Graphics Ultra            ATI Mach 8           5
   Boca Research 1024VGA         C&T 82c452           7
   ColorImage 2/3/4/5/6          ET4000               1
   CompuAdd Hi-Rez/Plus          ET4000               1
   Criterion Graphics Genie      Avance Logic        21
   Criterion Graphics Genie Pro  NCR                 11
   Datapath Magician             S3                  12
   Diamond Speedstar             ET4000               1
   Diamond Speedstar 24          ET4000               1
   Diamond Speedstar 24X         Paradise             2
   Diamond Speedstar Pro         Cirrus 542x         13
   Diamond Stealth VRAM          S3                  12
   Diamond Stealth VLB           S3                  12
   Diamond Stealth 32 PCI        Tseng ET4000         1
   Diamond Stealth 64            S3                  12
   Genoa 5x00 series             Tseng ET3000         0
   Genoa 7x00 series             Tseng ET4000         1
   Genoa 8x00 series             Tseng ET4000         1
   Genoa WindowsVGA              S3                  12
   Grafixstar 600                Tseng ET6000        27
   Hercules Dynamite             ET4000               1
   Hercules Dynamite Pro         ET4000               1
   Matrox Millenium              VESA                18
   Mentor W32                    ET4000               1
   Methius Premier               S3                  12
   miroCrystal                   S3                  12
   NT-200B                       Paradise             2
   Number Nine GXE Level VL      S3                  12
   Orchid Farenheit              S3                  12
   Orchid Kelvin 64-VLB          Cirrus 5434         13
   Orchid ProDesigner            ET3000               0
   Orchid ProDesigner II         ET4000               1
   Puretek VGA Ultra PT-2011F    Tseng ET3000         0
   Puretek VGA Ultra PT-2017     Trident              6
   Puretek VGA Ultra PT-2023     Cirrus 5422         13
   Puretek VGA Ultra PT-2030     NCR 77C22E          11
   Quadram Spectra               ET3000               0
   Qtronix QVA                   ET3000               0
   Sigma VGA Legend              ET4000               0
   Sota VGA/16                   ET3000               0
   SPD Windows Accelerator       S3                  12
   SPEA Mercury                  S3                  12
   SPEA Mirage                   S3                  12
   SPEA VEGA                     Cirrus 5426         13
   STB Ergo                      ET4000               1
   STB Lightspeed                ET4000               1
   STB Pegasus                   S3                  12
   STB Powergraph                S3                  12
   STB Sprint                    Trident              6
   Taxan GTS Turbo Series        ATI                  5
   Tecmar VGA ADGM               ET3000               0
   Toshiba VGA                   Paradise             2
   (T1950/T1950CS laptops)
   Truetech Hires                ET3000               0
   TVGA 890x                     Trident              6
   Video Logic 928Movie          S3                  12
   WA91                          S3                  12
   Willow Publishers             ET3000               0

This is only a selection of the numerous boards on the market. The list
will be updated on a regular basis. Users are encouraged to notify ISS
of any unlisted board/chipset combinations which are known to work.

Public domain SVGA identification programs are available free of charge
from ISS on receipt of a blank formatted HD DOS disk.

Many of the above cards are also VESA compatible and should therefore also be
usable with the VESA BIOS option ('chipset' number 18 or display type 13). All
non-Salford versions will auto-identify VESA compatible adapters and select
display type 13 accordingly.

#############################################################################

4. More About VESA Support
   ~~~~~~~~~~~~~~~~~~~~~~~
As indicated earlier, a generic display option is provided for use with
VESA compatible SVGA's (display type 13) along with a VESA BIOS 'chipset'
option (chipset 18) for use with MODEnn keywords. This requires that a
VESA compatible video BIOS be installed, either in the video hardware or
in a TSR.

4.1 VESA or non-VESA Settings ?
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~
Display type 13 is selected automatically in the non-Salford versions of
INTERACTER where a VESA-compatible video BIOS is identified. It can also
be forced in the Salford version as described earlier. This provides the
simplest and quickest video configuration option on a VESA compatible SVGA
It tells INTERACTER to interrogate the VESA BIOS to identify all of the
available SVGA modes. This works well on most machines. If auto-identification
via display type 13 gives problems set the display type to 10 and try
MODEnn initialisation file settings instead. It then becomes necessary to
decide whether to use VESA-compatible MODEnn settings or chipset-specific
alternatives. The latter requires that you know which type of chipset a given
VGA is based on.

Manufacturer-specific MODE11/MODE12 settings cause the video hardware
to be accessed directly for bank-switching purposes. This is normally
slightly quicker than the VESA BIOS (except in 800x600x16 mode which is
not bank-switched). The exact speed gain of using a manufacturer-specific
setting depends very much on the particular application and video type.

When selecting MODE10 settings, to identify an extended 16-colour text mode,
there is no particular advantage in using VESA-compatible settings over
manufacturer-specific ones. The VESA standard defines a smaller number of
extended text modes than some individual manufacturers, so required mode
dimensions are probably the only consideration here. i.e. Use whichever
MODE10 settings give you the text mode size you require. Performance is
not affected.

It's worth noting that MODEnn settings can in fact be used in combination
with display type 13, allowing identification of chipset-specific modes
alongside automatically identified VESA modes. e.g. Tseng Labs boards support
a 100x40x16 text mode and a 640x350x256 graphics mode, neither of which is
covered by the VESA standard.

4.2 VESAINFO Program
    ~~~~~~~~~~~~~~~~
A freely distributable program called VESAINFO.EXE is supplied which performs
several useful tasks :

(a) It identifies whether a VESA compatible video BIOS is currently installed.
    If not, a VESA TSR may have been supplied with the PC or SVGA adapter on a
    utilities disk. Alternatively, the 'Universal VESA VBE' video BIOS
    extension from SciTech Software is worth trying.

(b) If a VESA compatible video BIOS is found, VESAINFO lists the screen modes
    which the BIOS claims are currently available. If any are obviously wrong
    (e.g. 1024x768 on an internal notebook display) this is an indication that
    the BIOS is buggy and that display type 13 should *not* be used. Set the
    display type to 10 in this case and try to identify suitable MODEnn
    initialisation file settings.

(c) If a VESA compatible video BIOS is found, VESAINFO will also list the
    MODEnn keywords for each of the screen modes which the BIOS claims to
    support. Thse MODEnn records can be added to your initialisation file,
    as required, if display type 13 is not used. There should normally be
    no need to use these.

Remember, VESAINFO.EXE is FREELY DISTRIBUTABLE. Developers are encouraged to
distribute this program with their PC-based INTERACTER applications.

#############################################################################

5. Windows NT
   ~~~~~~~~~~
Users of Windows NT should be aware that SVGA graphics are not available in
DOS programs running in an NT DOS session. Do not try to use SVGA modes under
NT. INTERACTER will still auto-detect the presence of a VESA BIOS under NT
however, so set the INTERACTER display type explicitly to 10 under NT (via
the INTTERM environment variable or via the DISPLAY= initialisation file
keyword). This will force INTERACTER to only use standard VGA modes.

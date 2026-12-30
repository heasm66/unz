## UnZ

### Build native binaries

- **MacOS arm64**: `dotnet publish -c Release -r osx-arm64 --self-contained true -p:PublishSingleFile=true -p:PublishTrimmed=true`
- **MacOS intel**: `dotnet publish -c Release -r osx-x64 --self-contained true -p:PublishSingleFile=true -p:PublishTrimmed=true`
- **Windows x64**: `dotnet publish -c Release -r win-x64 -p:PublishAot=true -p:OptimizationPreference=Speed -p:StripSymbols=true` 
- **Windows x86**: `dotnet publish -c Release -r win-x86 -p:PublishAot=true -p:OptimizationPreference=Speed -p:StripSymbols=true`
- **Windows arm64**: `dotnet publish -c Release -r win-arm64 --self-contained true -p:PublishSingleFile=true -p:PublishTrimmed=true`
- **Linux x64**: `dotnet publish -c Release -r linux-x64 --self-contained true -p:PublishSingleFile=true -p:PublishTrimmed=true`
- **Linux arm64**: `dotnet publish -c Release -r linux-arm64 --self-contained true -p:PublishSingleFile=true -p:PublishTrimmed=true`

Precompiled binariers at: https://drive.google.com/drive/folders/1jl8Ym-6GzLiJgfdY8QORERw9Krvdk_-k
```
UnZ 0.18 (30th December 2026, in development) by Henrik Åsman, (c) 2021-2027
Usage: unz [option]... [file]
Unpack Z-machine file format information.

 -a                 Show the abbreviation sections.
 --abbrevs          Show the abbreviation insertion points in the strings.
 -d                 Show the dictionary section.
 -f                 Show all sections (default).
 -g                 Show the grammar section.
 --gametext         Output only a 'gametext.txt' format of all text in the file.
 -h, --help, /?     Show this help.
 --hexdump          Show raw hexdump before each section.
 -i                 Show the header section.
 --invisiclues      Show Object Tree in InvisiClues format.
 -m                 Show the memory map.
 -o                 Show the objects sections.
 -s                 Show the strings section.
 --syntax 0/txd     Use TXD default syntax for the z-code decompilation. (default)
          1/inform  Use Inform syntax for the z-code decompilation. (txd -a)
          2/ZAP     Use ZAP syntax for the z-code decompilation.
          3/pseudo  Use pseudo-code (Informish) syntax for the z-code decompilation.
 -u                 Show the unidentified sections.
 --utf8             Force output to UTF8 encoding (default is the console's encoding)
 -v                 Show the variable section.
 -x                 Show miscellaneous other sections.
 -z                 Show the z-code section.
 -z <hexaddress>    Show the single decompiled z-code routine at <hexaddress>
 --zverbose         Show detailed breakdown of z-code

Report bugs/suggestions to: heasm66@gmail.com
UnZ homepage: https://github.com/heasm66/unz


Changelog:
    0.18 2027-xx-xx
    ---------------
      * 
    0.17 2026-12-30
    ---------------
      * NET 11
      * Improved identification of END_OF_ROUTINE and END_OF_CODE
      * Guards for minimal file with no objects and no strings
      * Accept blorb-file (zblorb) as input
      * Abbreviation insert points don't show on default.
          --hide decrepated, replaced by --abbrevs
      * Improved support for utf8
      * Bug: Adjust for that Zilf 0.9 can under some circumstances 
             produce less than 96 abbreviations (FSTR?DUMMY)
      * Bug: Identify end of routines correctly, when QUIT
             is last before start of high strings
      * Bug: highest global and used globals computed wrong
      * Bug: improve logic dictword/packed address (ambiguity)
             in decoding properties on objects
      * Bug: Prevent crash when scanning for potential
             Inform6 grammar table v1
      * Bug: Fixed error when Zscii chars 155+ are in alphabet
      * Bug: Fixed error when calculating routine and strings
             addresses when FOFF <> SOFF for version 6 and 7
      * Bug: Empty strings printed without enclosing ".

    0.16 2025-07-10
    ---------------
      * Bug: stack.peek() should only be in if-statements
      * Bug: print_paddr handled variables wrong
      * Bug: Small strings area can make z-decoding go out of bounds 

    0.15 2025-07-04
    ---------------
      * Bug: Hexdump of EXTOP showed wrong byte-value
      * Bug: XCALL & IXCALL showed wrong type for operand 5-
      * Bug: @buffer_screen should have E_STORE
      * Bug: Store-var should be hex for syntax 0
      * Verbose description of opcodes (--zverbose)
      * Pseudo-code, Inform-ish syntax (syntax 3)

    0.14 2025-06-26
    ---------------
      * Bugfixes and refactoring
      * Fix GetBuildDate
      * Fix to illegal parameter use of WINGET in Zork0_242
      * Identify zork1-r5-sXXXXXX.z1 and zork1-r20-sXXXXXX.z3 as Zilch
      * Handle Inform5-files with no prepositions (Scott Adams)
      * Handle Zilch/Zilf where there are no ACTIONS (ziptest)
      * Allow split chunks of z-code (Bureaucracy)
      
    0.13 2024-12-27
    ---------------
      * Fixed bug that couldn't handle "no-verb" with 0 number_of_grammar_lines
        in Inform_GV2.
      * Inform6: Support for grammar version 3.
      * Support for unicode translation table.
      * Identify old compiled files right as Zilch(old Infocom files with oddly formed serials).
      * Accept files with no abbreviation tables.
      * Accept files with no objects.
      * Print object tree, special output for InvisiClues-files.
      * Dialog: Identify memory areas for heaps, predicates and scratch area.
      * Dialog: Mark data, that fills out so static mem - global start 
                always is at least 480 bytes, as padding. 

    0.12 2024-02-24
    ---------------
      * Call without options or file prints help (same as -h).
      * Cosmetic changes to printing in the objects section.
      * List calls from property, action and preaction/parsing in 
        z-code routine header.
      * List possible startingpoint for arrays in "undentified data",
        collected from opcodes loadb, loadw, storeb, storew and globals.

    0.11 2024-02-18
    ---------------
      * Minor bug fixes and error handling.
      * Handle corrupt adjective table (Curses_r7) for Inform5_ver1 grammar.

    0.10 2024-02-17
    ---------------
      * Initial commit.
```


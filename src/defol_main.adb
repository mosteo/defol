with AAA.Strings;

with Ada.Command_Line;
with Ada.Containers.Indefinite_Vectors;
with Ada.Environment_Variables; use Ada.Environment_Variables;
with Ada.Exceptions;

with Defol_Config;

with Den.FS;

with GNAT.IO;
with GNAT.OS_Lib;

with Parse_Args; use Parse_Args;

with Simple_Logging;
with Simple_Logging.Spinners;

with Defol.Cleanup;
with Defol.Deleting;
with Defol.Enumerating;
with Defol.Mapping;
with Defol.Matching;
with Defol.Summary;
with Defol_File_Ids;
with Defol_Terminal;
with Defol_Treemap;

with System;

procedure Defol_Main with
   Priority => System.Max_Priority -- Above matchers for progress
is
   package SL renames Simple_Logging;
   use type SL.Levels;

   AP : Parse_Args.Argument_Parser;

   Switch_Min_Hash : constant String := "minhash";
   Switch_Help     : constant String := "help";
   Switch_Version  : constant String := "version";
   Switch_Min_Size     : constant String := "minsize";
   Switch_Max_Size     : constant String := "maxsize";
   Switch_Quiet        : constant String := "quiet";
   Switch_Verbose      : constant String := "verbose";
   Switch_Debug        : constant String := "debug";
   Switch_Family       : constant String := "match-intra-tree";
   Switch_Outsiders    : constant String := "match-outsiders";
   Switch_Ratio        : constant String := "dirminratio";
   Switch_Dirsize      : constant String := "dirmindupsize";
   Switch_Delete_Files : constant String := "delete-files";
   Switch_Delete_Dirs  : constant String := "delete-dirs";
   Switch_Delete       : constant String := "delete";
   Switch_Dewit        : constant String := "dewit";
   Switch_Target_Primary : constant String := "target-primary";
   Switch_Cleanup      : constant String := "cleanup";
   Switch_Now          : constant String := "now";
   Switch_Namesake     : constant String := "namesake";
   Switch_Same_Path    : constant String := "same-path";
   Switch_Summary      : constant String := "summary";
   Switch_Summary_Depth  : constant String := "summary-depth";
   Switch_List_Unmatched : constant String := "list-unmatched";
   Switch_Report       : constant String := "report";
   Switch_No_Report    : constant String := "no-report";
   Switch_Mark_Older   : constant String := "mark-older";
   Switch_Atomic_Repos : constant String := "atomic-repos";
   Switch_Jobs         : constant String := "jobs";
   Switch_Map          : constant String := "map";
   Switch_Map_Style    : constant String := "map-style";
   Switch_Map_Width    : constant String := "map-width";

   package String_Vectors is
     new Ada.Containers.Indefinite_Vectors (Positive, String);

begin
   AP.Set_Prologue
     ("Find duplicate files and folders");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name         => Switch_Help,
                  Short_Option => 'h',
                  Long_Option  => "help",
                  Usage        => "Display this help text");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name         => Switch_Version,
                  Long_Option  => "version",
                  Usage        => "Display version information");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name         => Switch_Quiet,
                  Short_Option => 'q',
                  Long_Option  => "quiet",
                  Usage        => "Suppress all output except errors");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name         => Switch_Verbose,
                  Short_Option => 'v',
                  Long_Option  => "verbose",
                  Usage        => "Show detailed output (detail level)");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name         => Switch_Debug,
                  Short_Option => 'V',
                  Long_Option  => "debug",
                  Usage        => "Show debug output (most verbose)");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name         => Switch_Family,
                  Short_Option => 'i',
                  Long_Option  => "match-intra-tree",
                  Usage        => "Match files in same subtree"
                                  & " (requires multiple roots, as with one"
                                  & " it is always the case)");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name         => Switch_Outsiders,
                  Short_Option => 'o',
                  Long_Option  => "match-outsiders",
                  Usage        => "Allow matches between non-primary roots"
                                  & " (requires at least three roots)");

   AP.Add_Option (Make_Natural_Option (1),
                  Name         => Switch_Min_Size,
                  Short_Option => 'm',
                  Long_Option  => "min-size",
                  Usage        => "Do not consider files smaller than this"
                                  & " (default: 1 byte)");

   AP.Add_Option (Make_Natural_Option (0),
                  Name         => Switch_Max_Size,
                  Short_Option => 'M',
                  Long_Option  => "max-size",
                  Usage        => "Do not consider files larger than this"
                                  & " (default: 0, no limit)");

   AP.Add_Option (Make_Positive_Option (1024 * 1024),
                  Name         => Switch_Dirsize,
                  Short_Option => 'd',
                  Long_Option  => "dir-min-dup-size",
                  Usage        => "Minimum duplicated data in dir"
                                  & " to report (default: 1 MB)");

   AP.Add_Option (Make_String_Option ("0.5"),
                  Name         => Switch_Ratio,
                  Short_Option => 'r',
                  Long_Option  => "dir-min-ratio",
                  Usage        => "Minimum duplicated data ratio"
                                  & " (0.0 .. 1.0) in dir to report"
                                  & " (default: 0.5)");

   AP.Add_Option (Make_Natural_Option (512),
                  Name         => Switch_Min_Hash,
                  Short_Option => 't',
                  Long_Option  => "hash-threshold",
                  Usage        => "Size at which SHA3 is used"
                                  & " rather than bitwise comparison"
                                  & " (default: 512 bytes)");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name         => Switch_Delete_Files,
                  Long_Option  => "delete-files",
                  Usage        => "Delete duplicate files"
                                  & " (dry-run unless --dewit)");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name         => Switch_Delete_Dirs,
                  Long_Option  => "delete-dirs",
                  Usage        => "Delete duplicate dirs"
                                  & " (dry-run unless --dewit)");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name         => Switch_Delete,
                  Long_Option  => "delete",
                  Usage        => "Same as --delete-files --delete-dirs"
                                  & " (dry-run unless --dewit)");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name         => Switch_Dewit,
                  Long_Option  => "dewit",
                  Usage        => "Actually perform deletions");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name         => Switch_Target_Primary,
                  Short_Option => 'p',
                  Long_Option  => "target-primary",
                  Usage        => "Reverse targeting: delete files in "
                                  & "primary tree, keep others "
                                  & "(incompatible with single root mode)");

   AP.Add_Option (Make_String_Option (""),
                  Name         => Switch_Report,
                  Long_Option  => "report",
                  Usage        => "File to write the report to, overwriting"
                                  & " any previous contents (default:"
                                  & " defol_report.txt)");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name         => Switch_No_Report,
                  Long_Option  => "no-report",
                  Usage        => "Do not write any report file");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name         => Switch_Mark_Older,
                  Long_Option  => "mark-older",
                  Usage        => "Add a line to the report for each file"
                                  & " that would be deleted and is older"
                                  & " than all copies that would be kept"
                                  & " (incompatible with --no-report)");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name         => Switch_Cleanup,
                  Long_Option  => "cleanup",
                  Usage        => "Delete any report file with the default "
                                  & "name in current directory or recursively "
                                  & "below, except the one given with "
                                  & "--report");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name        => Switch_Now,
                  Long_Option => "now",
                  Usage       => "Delete files immediately during matching"
                                 & " (requires --dewit and file deletion;"
                                 & " directory deletions are still deferred)");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name        => Switch_Namesake,
                  Long_Option => "namesake",
                  Usage       => "Only find duplicates among files with same"
                                 & " name");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name        => Switch_Same_Path,
                  Long_Option => "same-path",
                  Usage       => "Only find duplicates among files with same"
                                 & " path relative to their roots"
                                 & " (requires multiple roots;"
                                 & " implies --namesake)");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name        => Switch_Atomic_Repos,
                  Long_Option => "atomic-repos",
                  Usage       => "Delete nothing in a repository (topmost"
                                 & " folder with .git, .hg or .svn within"
                                 & " the given paths) unless all its files"
                                 & " would be deleted. Hint: use with -m 0,"
                                 & " as otherwise empty files are skipped"
                                 & " and so the repositories with any of"
                                 & " them are kept; and with --delete, as"
                                 & " --delete-dirs alone may delete only"
                                 & " some of their folders"
                                 & " (incompatible with --now)");

   AP.Add_Option (Make_Natural_Option (0),
                  Name         => Switch_Jobs,
                  Short_Option => 'j',
                  Long_Option  => "jobs",
                  Usage        => "Set number of matching tasks"
                                  & " (default: 0, as many as CPUs)");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name         => Switch_Summary,
                  Long_Option  => "summary",
                  Usage        => "Print a table with the matched and"
                                  & " remaining data in the folders where"
                                  & " deletions"
                                  & " would happen (requires multiple"
                                  & " roots)");

   AP.Add_Option (Make_Positive_Option (1),
                  Name         => Switch_Summary_Depth,
                  Long_Option  => "summary-depth",
                  Usage        => "Levels of folders in the summary"
                                  & " (default: 1; requires --summary)");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name         => Switch_List_Unmatched,
                  Long_Option  => "list-unmatched",
                  Usage        => "Include in the report the files without a"
                                  & " match, or not compared, in the folders"
                                  & " where deletions would happen (requires"
                                  & " multiple roots)");

   AP.Add_Option (Make_Boolean_Option (False),
                  Name         => Switch_Map,
                  Long_Option  => "map",
                  Usage        => "Draw a map of the duplicated data in one"
                                  & " folder, or in two side by side"
                                  & " (incompatible with deletions)");

   AP.Add_Option (Make_String_Option ("auto"),
                  Name         => Switch_Map_Style,
                  Long_Option  => "map-style",
                  Usage        => "Style of the map: ansi, ascii, utf8 or auto"
                                  & " (default: auto, ansi if in a"
                                  & " terminal and NO_COLOR is unset;"
                                  & " requires --map)");

   AP.Add_Option (Make_Natural_Option (0),
                  Name         => Switch_Map_Width,
                  Long_Option  => "map-width",
                  Usage        => "Width of the whole map, in characters"
                                  & " (default: the COLUMNS environment"
                                  & " variable if exported, or the width of"
                                  & " the terminal, or 80; requires --map)");

   --  AP.Append_Positional(Make_String_Option ("."), "FIRST_ROOT");
   AP.Allow_Tail_Arguments ("PATH");

   AP.Parse_Command_Line;

   if AP.Parse_Success and then AP.Boolean_Value (Switch_Version) then
      GNAT.IO.Put_Line (Defol_Config.Crate_Name & " " &
                        Defol_Config.Crate_Version);
      GNAT.OS_Lib.OS_Exit (0);
   elsif AP.Parse_Success and then AP.Boolean_Value (Switch_Help) then
      AP.Usage;
      GNAT.IO.Put_Line ("");
      GNAT.IO.Put_Line
        ("The report shows 'keep' or 'dele' to indicate what would be");
      GNAT.IO.Put_Line
        ("deleted if --delete-files/dirs plus --dewit were passed.");
      GNAT.IO.Put_Line ("");
      GNAT.IO.Put_Line ("Deletion Logic:");
      GNAT.IO.Put_Line ("");
      GNAT.IO.Put_Line ("Files:");
      GNAT.IO.Put_Line ("  - File names are ignored, only contents matter,");
      GNAT.IO.Put_Line ("    unless --namesake or --same-path are used.");
      GNAT.IO.Put_Line
        ("  - Single tree mode: keeps first occurrence, deletes rest.");
      GNAT.IO.Put_Line ("  - Multiple trees: keeps all in primary tree, " &
                        "deletes outside copies.");
      GNAT.IO.Put_Line ("  - Primary tree is the first path given on " &
                        "command line.");
      GNAT.IO.Put_Line
        ("  - In reverse mode (--target-primary), deletes files in ");
      GNAT.IO.Put_Line
        ("    primary tree that appear in other trees. Nothing is");
      GNAT.IO.Put_Line
        ("    deleted in other trees. All copies in the primary tree");
      GNAT.IO.Put_Line ("    are deleted if there is more than one.");
      GNAT.IO.Put_Line
        ("  - Files reported as LINKED don't free any space when deleted, as");
      GNAT.IO.Put_Line ("    other hard links to their data would remain.");
      GNAT.IO.Put_Line
        ("  - Nothing is deleted in a folder found through several paths,");
      GNAT.IO.Put_Line ("    e.g. because of a bind mount.");
      GNAT.IO.Put_Line
        ("  - Dates are ignored. The closing report has the number of files");
      GNAT.IO.Put_Line
        ("    to delete that are older than all copies to keep, if any.");
      GNAT.IO.Put_Line ("");
      GNAT.IO.Put_Line ("Folders:");
      GNAT.IO.Put_Line
        ("  - Names are part of the content, so only folders with ");
      GNAT.IO.Put_Line ("    identical contents will have 100% overlap.");
      GNAT.IO.Put_Line ("  - Single tree mode: never deletes folders.");
      GNAT.IO.Put_Line
        ("  - Multiple trees: only deletes if ALL conditions met:");
      GNAT.IO.Put_Line ("    - Folder has 100% overlap ratio (1.0).");
      GNAT.IO.Put_Line ("    - Folder is outside primary tree.");
      GNAT.IO.Put_Line ("    - Other folder in pair is in primary tree.");
      GNAT.IO.Put_Line ("  - Never deletes when both folders outside " &
                        "primary tree.");
      GNAT.IO.Put_Line ("  - Never deletes when both folders in " &
                        "primary tree.");
      GNAT.IO.Put_Line ("");
      GNAT.IO.Put_Line
        ("The exit code is 1 if anything couldn't be deleted.");
      GNAT.IO.Put_Line ("");
      GNAT.IO.Put_Line ("Map (--map):");
      GNAT.IO.Put_Line
        ("  - Boxes are folders, with area proportional to their size.");
      GNAT.IO.Put_Line
        ("  - With one folder, shows the duplicates within it.");
      GNAT.IO.Put_Line
        ("  - With two folders, shows each one in half of the map, at its");
      GNAT.IO.Put_Line
        ("    own scale. The first one is kept and deletions would happen");
      GNAT.IO.Put_Line
        ("    in the second one, or the reverse with --target-primary.");
      GNAT.IO.Put_Line
        ("  - A box named +N groups N folders too small to be shown.");
      GNAT.IO.Put_Line ("");
      GNAT.IO.Put_Line ("Status line fields (shown only in a terminal):");
      GNAT.IO.Put_Line
        ("[<overall progress>%][<read>/<total>GB]"
         & "[files:<done>/<total>]"
         & "[size:<current>" & SL.U ("·") & "<i>/<n>]"
         & "[dup:<files>/<size>GB]"
         & "[tasks:<active>]"
         & "[pairs:<done>/<generated>/<remaining in size>]"
         & "[gen:<paired for size>/<possible for size>]");
      GNAT.OS_Lib.OS_Exit (0);
   elsif not AP.Parse_Success then
      GNAT.IO.Put_Line ("Error while parsing command-line arguments: "
                        & AP.Parse_Message);
      GNAT.IO.Put_Line ("Use -h/--help for usage.");
      GNAT.OS_Lib.OS_Exit (1);
   end if;

   --  This must precede anything that may emit warnings

   if AP.Boolean_Value (Switch_Quiet) then
      Simple_Logging.Level := Simple_Logging.Error;
   elsif AP.Boolean_Value (Switch_Debug)
     or else Exists ("DEFOL_DEBUG")
   then
      Simple_Logging.Level := Simple_Logging.Debug;
   elsif AP.Boolean_Value (Switch_Verbose)
     or else Exists ("DEFOL_VERBOSE")
   then
      Simple_Logging.Level := Simple_Logging.Detail;
   else
      Simple_Logging.Level := Simple_Logging.Warning;
   end if;

   declare
      Delete_Files_Mode : constant Boolean :=
        AP.Boolean_Value (Switch_Delete_Files)
        or else AP.Boolean_Value (Switch_Delete);
      Delete_Dirs_Mode  : constant Boolean :=
        AP.Boolean_Value (Switch_Delete_Dirs)
        or else AP.Boolean_Value (Switch_Delete);
      Dewit_Mode        : constant Boolean :=
        AP.Boolean_Value (Switch_Dewit);
      Target_Primary_Mode : constant Boolean :=
        AP.Boolean_Value (Switch_Target_Primary);
      Cleanup_Mode : constant Boolean :=
        AP.Boolean_Value (Switch_Cleanup);
      Now_Mode : constant Boolean :=
        AP.Boolean_Value (Switch_Now);
      Namesake_Mode : constant Boolean :=
        AP.Boolean_Value (Switch_Namesake);
      Same_Path_Mode : constant Boolean :=
        AP.Boolean_Value (Switch_Same_Path);
      Atomic_Repos_Mode : constant Boolean :=
        AP.Boolean_Value (Switch_Atomic_Repos);
      Jobs_Mode : constant Natural :=
        AP.Integer_Value (Switch_Jobs);
      Summary_Mode : constant Boolean :=
        AP.Boolean_Value (Switch_Summary);
      List_Unmatched_Mode : constant Boolean :=
        AP.Boolean_Value (Switch_List_Unmatched);
      Report_Path : constant String :=
        AP.String_Value (Switch_Report);
      No_Report_Mode : constant Boolean :=
        AP.Boolean_Value (Switch_No_Report);
      Mark_Older_Mode : constant Boolean :=
        AP.Boolean_Value (Switch_Mark_Older);
      Map_Mode : constant Boolean :=
        AP.Boolean_Value (Switch_Map);

      procedure Error_Exit (Message : String) is
      begin
         GNAT.IO.Put_Line ("Error: " & Message);
         GNAT.IO.Put_Line ("Use -h/--help for usage.");
         GNAT.OS_Lib.OS_Exit (1);
      end Error_Exit;

      -------------
      -- Require --
      -------------

      procedure Require (Switch    : String;
                         Condition : Boolean;
                         Needed    : String)
      is
         --  Reject switches that would be ignored because of something else
         --  missing in the command line, even if their value is the default.
      begin
         if AP (Switch).Set and then not Condition then
            Error_Exit ("--" & Switch & " requires " & Needed);
         end if;
      end Require;

      --  Collect, normalize, and deduplicate root paths from the command line.
      --  Handles: empty args (default to '.'), duplicate paths (warn + skip),
      --  paths-inside-other-paths (error), and softlinks (warn + skip).
      --  Uses Den.FS.Full + Den.Scrub normalization throughout.
      function Build_Roots return String_Vectors.Vector is
         use AAA.Strings;
         Sep    : constant Character := GNAT.OS_Lib.Directory_Separator;
         Result : String_Vectors.Vector;
      begin
         if AP.Tail.Is_Empty then
            Simple_Logging.Warning ("No locations given, using '.'");
            Result.Append (Den.FS.Full ("."));
            return Result;
         end if;

         for Path_Arg of AP.Tail loop
            declare
               use type Den.Kinds;
               Scrubbed : constant Den.Path  := Den.Scrub (Path_Arg);
               Kind     : constant Den.Kinds := Den.Kind (Scrubbed);
            begin
               if Kind not in Den.Directory | Den.File | Den.Softlink then
                  Simple_Logging.Error ("Cannot process: " & Path_Arg
                                        & ", it is a " & Kind'Image);
                  GNAT.OS_Lib.OS_Exit (1);
               end if;

               if Kind = Den.Softlink then
                  Simple_Logging.Warning
                    ("Skipping symbolic link: " & Path_Arg);
               else
                  declare
                     Full    : constant Den.Path := Den.FS.Full (Scrubbed);
                     Already : Boolean := False;
                  begin
                     for Existing of Result loop
                        if Existing = Full then
                           Already := True;
                           Simple_Logging.Warning
                             ("Root '" & Full & "' is repeated, "
                              & "ignoring all but first occurrence");
                           exit;
                        elsif Has_Prefix (Existing & Sep, Full & Sep) then
                           Simple_Logging.Error
                             ("Root '" & Full & "' is inside root '"
                              & Existing & "'");
                           GNAT.OS_Lib.OS_Exit (1);
                        elsif Has_Prefix (Full & Sep, Existing & Sep) then
                           Simple_Logging.Error
                             ("Root '" & Existing & "' is inside root '"
                              & Full & "'");
                           GNAT.OS_Lib.OS_Exit (1);
                        end if;
                     end loop;

                     if not Already then
                        Result.Append (Full);
                     end if;
                  end;
               end if;
            end;
         end loop;

         return Result;
      end Build_Roots;

      Valid_Roots : constant String_Vectors.Vector := Build_Roots;

      Several_Roots : constant Boolean := Natural (Valid_Roots.Length) > 1;

      ---------------
      -- Map_Style --
      ---------------

      function Map_Style return Defol_Treemap.Modes is
         Style : constant String := AP.String_Value (Switch_Map_Style);
      begin
         if Style = "ansi" then
            return Defol_Treemap.ANSI;
         elsif Style = "utf8" then
            return Defol_Treemap.UTF8;
         elsif Style = "ascii" then
            return Defol_Treemap.Plain;
         elsif Style /= "auto" then
            Error_Exit
              ("--map-style must be one of: auto, ansi, ascii, utf8");
         end if;

         return (if Defol_Terminal.Is_TTY and then Value ("NO_COLOR", "") = ""
                 then Defol_Treemap.ANSI
                 else Defol_Treemap.Plain);
      end Map_Style;

      Map_Drawing : constant Defol_Treemap.Modes := Map_Style;

      --  Instantiate the generic Defol package with default values
      package Defol_Instance is new Defol
        (SMALL             => AP.Integer_Value (Switch_Min_Hash),
         Min_Overlap_Size  => AP.Integer_Value (Switch_Dirsize),
         Min_Overlap_Ratio => Float'Value (AP.String_Value (Switch_Ratio)),
         Min_Size          => AP.Integer_Value (Switch_Min_Size),
         Max_Size          => AP.Integer_Value (Switch_Max_Size),
         Namesake          => Namesake_Mode,
         Same_Path         => Same_Path_Mode,
         Atomic_Repos      => Atomic_Repos_Mode,
         Max_Jobs          => Jobs_Mode,
         Match_Family      => not Several_Roots
                              or else AP.Boolean_Value (Switch_Family),
         Match_Outsiders   => AP.Boolean_Value (Switch_Outsiders),
         Delete_Files_Mode => Delete_Files_Mode,
         Delete_Dirs_Mode  => Delete_Dirs_Mode,
         Dewit_Mode        => Dewit_Mode,
         Target_Primary    => Target_Primary_Mode,
         Write_Report      => not No_Report_Mode,
         Mark_Older        => Mark_Older_Mode,
         Report_Path       => Report_Path);

      --  Import the instantiated package for convenience
      use Defol_Instance;
      use type Den.Kinds;

      --  Instantiate the enumerating package
      package Defol_Enumerating is new Defol_Instance.Enumerating
      with Unreferenced;

      --  Instantiate the matching package
      package Defol_Matching is new Defol_Instance.Matching
      with Unreferenced;

      --  Instantiate the deleting package which creates a single deleter task
      package Defol_Deleting is new Defol_Instance.Deleting;

      package Defol_Mapping is new Defol_Instance.Mapping;
   begin
      --  Validate some arguments. Although we have already launched tasks, in
      --  case of failure we are going to exit with code 1, so no harm is done.

      --  Validate: conflicting verbosity flags
      declare
         Verbosity_Count : Natural := 0;
      begin
         if AP.Boolean_Value (Switch_Quiet) then
            Verbosity_Count := Verbosity_Count + 1;
         end if;
         if AP.Boolean_Value (Switch_Verbose) then
            Verbosity_Count := Verbosity_Count + 1;
         end if;
         if AP.Boolean_Value (Switch_Debug) then
            Verbosity_Count := Verbosity_Count + 1;
         end if;

         if Verbosity_Count > 1 then
            Error_Exit
              ("Cannot combine --quiet, --verbose, and --debug flags");
         end if;
      end;

      --  Validate: ratio must be between 0.0 and 1.0
      declare
         Ratio : constant Float :=
           Float'Value (AP.String_Value (Switch_Ratio));
      begin
         if Ratio < 0.0 or else Ratio > 1.0 then
            Error_Exit ("--dir-min-ratio must be between 0.0 and 1.0");
         end if;
      exception
         when Constraint_Error =>
            Error_Exit
              ("Invalid value for --dir-min-ratio: " &
               AP.String_Value (Switch_Ratio));
      end;

      --  Validate: files in the same tree can't have the same relative path
      if Same_Path_Mode and then AP.Boolean_Value (Switch_Family) then
         Error_Exit
           ("--same-path cannot be combined with --match-intra-tree");
      end if;

      --  Validate: switches that depend on the number of roots
      Require (Switch_Same_Path, Several_Roots, "multiple roots");
      Require (Switch_Family, Several_Roots, "multiple roots");
      Require (Switch_Summary, Several_Roots, "multiple roots");
      Require (Switch_List_Unmatched, Several_Roots, "multiple roots");
      Require (Switch_Target_Primary, Several_Roots, "multiple roots");
      Require (Switch_Outsiders, Natural (Valid_Roots.Length) > 2,
               "at least three roots");

      --  Validate: switches that depend on other switches
      Require (Switch_Dewit, Delete_Files_Mode or else Delete_Dirs_Mode,
               "at least one of: --delete-files, --delete-dirs, --delete");
      Require (Switch_Now, Dewit_Mode, "--dewit");
      Require (Switch_Now, Delete_Files_Mode,
               "at least one of: --delete-files, --delete");
      Require (Switch_Summary_Depth, Summary_Mode, "--summary");
      Require (Switch_Map_Style, Map_Mode, "--map");
      Require (Switch_Map_Width, Map_Mode, "--map");

      --  Validate: repositories can only be judged when matching is complete
      if Atomic_Repos_Mode and then Now_Mode then
         Error_Exit ("--atomic-repos cannot be combined with --now");
      end if;

      --  Validate: report destination
      Require (Switch_Report, Report_Path /= "", "a file name");
      if No_Report_Mode then
         if Report_Path /= "" then
            Error_Exit ("--no-report cannot be combined with --report");
         elsif List_Unmatched_Mode then
            Error_Exit ("--no-report cannot be combined with"
                        & " --list-unmatched");
         elsif Mark_Older_Mode then
            Error_Exit ("--no-report cannot be combined with --mark-older");
         end if;
      elsif Report_Path /= ""
        and then (for some Path of Valid_Roots =>
                    Defol_File_Ids.Same_File
                      (Defol_File_Ids.Identify (Path),
                       Defol_File_Ids.Identify
                         (GNAT.OS_Lib.Normalize_Pathname (Report_Path))))
      then
         Error_Exit ("--report cannot be one of the paths to compare");
      end if;

      --  Validate: --map is only for viewing, and needs one or two folders
      if Map_Mode then
         if Delete_Files_Mode or else Delete_Dirs_Mode or else Dewit_Mode
           or else Now_Mode
         then
            Error_Exit ("--map cannot be combined with deletion switches");
         elsif Natural (Valid_Roots.Length) > 2 then
            Error_Exit ("--map requires at most two folders");
         elsif (for some Path of Valid_Roots =>
                  Den.Kind (Path) /= Den.Directory)
         then
            Error_Exit ("--map only works with folders");
         elsif AP (Switch_Map_Width).Set
           and then AP.Integer_Value (Switch_Map_Width)
                      not in Defol_Mapping.Widths
         then
            Error_Exit ("--map-width must be between"
                        & Defol_Mapping.Widths'First'Image & " and"
                        & Defol_Mapping.Widths'Last'Image);
         end if;
      end if;

      Simple_Logging.ASCII_Only := False;
      if GNAT.OS_Lib.Pid_To_Integer (GNAT.OS_Lib.Current_Process_Id) mod 2 = 0
      then
         Simple_Logging.Set_Spinner (Simple_Logging.Spinners.Eight_Short);
      else
         Simple_Logging.Set_Spinner (Simple_Logging.Spinners.Eight);
      end if;

      --  Don't show progress when nobody would see it, or wants to
      Simple_Logging.Is_TTY :=
        Defol_Terminal.Is_TTY and then SL.Level > SL.Error;

      Single_Root := not Several_Roots;

      if Valid_Roots.Is_Empty then
         Logger.Error ("No valid roots to process");
         GNAT.OS_Lib.OS_Exit (1);
      end if;

      --  Once there can't be other errors in the arguments, overwrite the
      --  report. This must precede enumeration for it to be ignored there.
      if Report_Path /= "" then
         declare
            Success : Boolean;
         begin
            Pending_Items.Open_Report_File (Success);
            if not Success then
               Error_Exit ("Cannot create report file: " & Report_Path);
            end if;
         end;
      end if;

      --  Create items for each validated root path (Build_Roots already
      --  handled deduplication, softlink skipping, and containment checks).
      for Full_Path of Valid_Roots loop
         declare
            Kind     : constant Den.Kinds := Den.Kind (Full_Path);
            New_Item : Item_Ptr;
         begin
            if Kind = Den.File then
               New_Item := New_File (Full_Path, null);
            else
               New_Item := New_Dir (Full_Path, null);
            end if;

            if First_Root = null then
               First_Root := New_Item;
            end if;

            New_Item.Root := New_Item;
            Items.Add (Full_Path, New_Item);

            if Kind = Den.File then
               Pending_Items.Add (New_Item);
            else
               Pending_Dirs.Add (New_Item);
               Enumeration_Stats.Increment_Dirs_Found;
            end if;
         end;
      end loop;

      if not Single_Root then
         Logger.Info ("Reference path: " & First_Root.Path);
         Logger.Debug ("Operating in multiple-root mode");
      else
         Logger.Debug ("Operating in single-root mode");
      end if;

      Pending_Dirs.Mark_Done;
      --  We mark "this" enumerator as done now that the other enumerators are
      --  processing the roots. This reduces the count of busy enumerators,
      --  which was initialized at 1 in the package spec.

      Pending_Dirs.Wait_For_Enumeration;

      Logger.Completed ("Enumerated"
                        & Enumerated_Folder_Count'Image & " folders and"
                        & Enumeration_Stats.Get_Files_Found'Image & " files");

      --  Debug output to check results
      if Simple_Logging.Level = Simple_Logging.Debug then
         Pending_Items.Debug;
      end if;

      if Now_Mode then
         Defol_Deleting.Deleter.Start;
      end if;

      Logger.Step ("Matching");
      --  When the first items to match are really big, it may be a while
      --  until first matching feedback is emitted. This signals matching
      --  started.

      --  Matcher tasks start automatically and will process all items
      loop
         select
            Pending_Items.Wait_For_Matching;
            exit;
         or
            delay Simple_Logging.Spinner_Period;
            Pending_Items.Progress;
         end select;
      end loop;

      Logger.Completed ("Matching finished");

      if List_Unmatched_Mode then
         Pending_Items.Report_Remaining;
      end if;

      --  Ensure report file is properly closed
      Pending_Items.Finalize_Report_File;

      Deletions :
      begin
         if not Now_Mode then
            Defol_Deleting.Deleter.Start;
         end if;

         if Delete_Dirs_Mode then
            Defol_Instance.Pending_Items.Process_Folder_Deletions;
         end if;

         --  Shutdown the deletion queue and wait for Deleter task to finish
         Defol_Instance.Pending_Items.Shutdown_Deletion_Queue;
         --  No need to explicitly wait, as Process_Folder_Deletions will have
         --  put items in the queue, and the deleter task continues until the
         --  queue is empty.

         --  Wait for deletions to complete
         Defol_Deleting.Deleter.Done;

         --  Add completed message with counts
         if Delete_Files_Mode or else Delete_Dirs_Mode then
            Logger.Completed
              ((if Dewit_Mode
                then "Deleted"
                else "Skipped deletion of")
               & Pending_Items.Files_Deleted'Image & " files and"
               & Pending_Items.Folders_Deleted'Image & " folders with"
               & Pending_Items.Deletion_Errors_Count'Image & " errors");
         end if;

         --  Report deletion summary if any deletion mode was enabled
         if Delete_Files_Mode or else Delete_Dirs_Mode then
            if Simple_Logging.Level > Simple_Logging.Error then
               Defol_Instance.Pending_Items.Report_Deletion_Summary;
            end if;

            --  Errors are shown even with --quiet
            Defol_Instance.Pending_Items.Report_Deletion_Errors;
         end if;
      end Deletions;

      if Summary_Mode then
         declare
            package Defol_Summary is new Defol_Instance.Summary;
         begin
            Defol_Summary.Print_Summary
              (Depth => AP.Integer_Value (Switch_Summary_Depth));
         end;
      end if;

      if Map_Mode then
         Defol_Mapping.Print_Map
           (Map_Drawing, AP.Integer_Value (Switch_Map_Width));
      end if;

      --  Perform cleanup if requested
      if Cleanup_Mode then
         declare
            package Defol_Cleanup is new Defol_Instance.Cleanup;
         begin
            Defol_Cleanup.Perform_Cleanup;
         end;
      end if;

      --  Print closing report
      Pending_Items.Print_Closing_Report (Cleanup_Mode);

      if Pending_Items.Deletion_Errors_Count > 0 then
         Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      end if;
   end;

exception
   when E : others =>
      SL.Error ("Main Error: " & Ada.Exceptions.Exception_Message (E));
      raise;
end Defol_Main;

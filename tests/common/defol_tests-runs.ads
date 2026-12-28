with AAA.Strings;

private with Ada.Finalization;
private with Ada.Strings.Unbounded;

with GNAT.OS_Lib;

package Defol_Tests.Runs is

   On_Windows : constant Boolean := GNAT.OS_Lib.Directory_Separator = '\';

   --  Run the actual defol executable on temporary files. Linking the Defol
   --  generic into a test isn't practical as it launches tasks on elaboration.

   type Sandbox is tagged limited private;
   --  A temporary folder, deleted when it goes out of scope. It becomes the
   --  current directory on first use, so there must be only one at a time. All
   --  paths below are relative to it and use '/' as separator.

   procedure Add_File (This    : in out Sandbox;
                       Path    : String;
                       Content : String);
   --  Creates also any missing parent folders

   procedure Set_Date (This   : in out Sandbox;
                       Path   : String;
                       Year   : Positive;
                       Second : Natural := 0);
   --  Set the modification time of an existing file to the given second of
   --  that year (below 60).

   --  The following ones work in all systems, or else raise Program_Error, so
   --  that nothing is left untested inadvertently.

   procedure Add_Hard_Link (This     : in out Sandbox;
                            Path     : String;
                            Existing : String);
   --  Path will be a hard link to the Existing file

   procedure Add_Soft_Link (This   : in out Sandbox;
                            Path   : String;
                            Target : String);
   --  Same for a symbolic link. The target is relative to the folder of the
   --  link, and may not exist. Windows requires developer mode or running as
   --  administrator.

   procedure Make_Unreadable (This : in out Sandbox;
                              Path : String);
   --  Prevent reading an existing file or folder. It can't work when running
   --  as root.

   type Folder_Links is (Symbolic, Junction);

   Last_Folder_Link : constant Folder_Links :=
                        (if On_Windows then Junction else Symbolic);
   --  Junctions exist only in Windows, where anybody can create them

   procedure Add_Folder_Link (This   : in out Sandbox;
                              Path   : String;
                              Target : String;
                              Kind   : Folder_Links)
     with Pre => Kind <= Last_Folder_Link;
   --  As Add_Soft_Link, but the target must be an existing folder

   procedure Prevent_Deletions (This : in out Sandbox;
                                Path : String);
   --  Of anything that is now directly in an existing folder, but not deeper.
   --  It can't work when running as root.

   procedure Make_Read_Only (This : in out Sandbox;
                             Path : String);
   --  Prevent changes in an existing file

   Has_Pipes : constant Boolean := not On_Windows;
   --  Windows doesn't have anything like them in folders

   procedure Add_Pipe (This : in out Sandbox;
                       Path : String)
     with Pre => Has_Pipes;
   --  Create a named pipe in an existing folder

   function Exists (This : in out Sandbox; Path : String) return Boolean;

   function Run (This      : in out Sandbox;
                 Arguments : String) return Integer;
   --  Run defol with the given space-separated arguments and return its exit
   --  code. Any report from a previous run is removed first.

   procedure Run (This      : in out Sandbox;
                  Arguments : String);
   --  Same, but fail if the exit code isn't 0

   function Output (This : Sandbox) return String;
   --  Everything printed by the last run, with LF as line end

   function Printed (This : Sandbox; Words : String) return Boolean;
   --  True if there is a line in the output of the last run with exactly these
   --  words, no matter the spaces between them.

   Default_Report : constant String := "defol_report.txt";

   function Report_Lines (This : in out Sandbox;
                          File : String := Default_Report)
                          return AAA.Strings.Vector;
   --  Empty if there is no report

   function Reported (This   : in out Sandbox;
                      Path   : String := "";
                      Word   : String := "";
                      File   : String := Default_Report) return Natural;
   --  Number of lines in the report for the given file or folder and with the
   --  given word (e.g. keep/dele, or the kind). When empty, any is good.

private

   use Ada.Strings.Unbounded;

   type Sandbox is new Ada.Finalization.Limited_Controlled with record
      Path    : Unbounded_String; --  Absolute
      Output  : Unbounded_String;
      Special : AAA.Strings.Vector; --  Pipes and links other than hard
      Locked  : AAA.Strings.Vector; --  With modified permissions
   end record;

   overriding procedure Finalize (This : in out Sandbox);

end Defol_Tests.Runs;

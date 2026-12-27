private with Ada.Finalization;
private with Ada.Strings.Unbounded;

package Defol_Tests.Runs is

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

   function Exists (This : in out Sandbox; Path : String) return Boolean;

   function Run (This      : in out Sandbox;
                 Arguments : String) return Integer;
   --  Run defol with the given space-separated arguments and return its exit
   --  code. Any report from a previous run is removed first.

   procedure Run (This      : in out Sandbox;
                  Arguments : String);
   --  Same, but fail if the exit code isn't 0

   function Output (This : Sandbox) return String;
   --  Everything printed by the last run

   function Reported (This   : in out Sandbox;
                      Path   : String := "";
                      Action : String := "") return Natural;
   --  Number of lines in the report for the given file or folder and with the
   --  given action (keep/dele). When empty, any of them is good.

private

   use Ada.Strings.Unbounded;

   type Sandbox is new Ada.Finalization.Limited_Controlled with record
      Path   : Unbounded_String; --  Absolute
      Output : Unbounded_String;
   end record;

   overriding procedure Finalize (This : in out Sandbox);

end Defol_Tests.Runs;

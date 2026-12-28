with Ada.Command_Line;
with Ada.Directories;
with Ada.Streams.Stream_IO;

with GNAT.IO;
with GNAT.OS_Lib;

package body Defol_Tests.Runs is

   package Dirs renames Ada.Directories;
   package OS renames GNAT.OS_Lib;

   Output_File : constant String := "output.txt";

   Bin_Dir : constant String :=
     Dirs.Containing_Directory
       (Dirs.Full_Name (Ada.Command_Line.Command_Name));
   --  Where the tests are. Obtained before changing the current directory.

   Defol_Exe : constant String :=
     Dirs.Compose
       (Dirs.Compose
          (Dirs.Containing_Directory (Dirs.Containing_Directory (Bin_Dir)),
           "bin"),
        "defol" & (if OS.Directory_Separator = '\' then ".exe" else ""));

   -----------
   -- Enter --
   -----------

   procedure Enter (This : in out Sandbox) is
      Path : constant String :=
               Dirs.Compose
                 (Bin_Dir,
                  "sandbox-"
                  & AAA.Strings.Trim
                    (OS.Pid_To_Integer (OS.Current_Process_Id)'Image));
   begin
      if This.Path = "" then
         Dirs.Create_Directory (Path);
         Dirs.Set_Directory (Path);
         This.Path := To_Unbounded_String (Dirs.Current_Directory);
         --  Any softlinks in the path are resolved in this way
      end if;
   end Enter;

   --------------
   -- Add_File --
   --------------

   procedure Add_File (This    : in out Sandbox;
                       Path    : String;
                       Content : String)
   is
      use Ada.Streams.Stream_IO;
      File : File_Type;
   begin
      This.Enter;
      if (for some Char of Path => Char = '/') then
         Dirs.Create_Path (Dirs.Containing_Directory (Path));
      end if;
      Create (File, Out_File, Path);
      String'Write (Stream (File), Content);
      Close (File);
   end Add_File;

   --------------
   -- Set_Date --
   --------------

   procedure Set_Date (This   : in out Sandbox;
                       Path   : String;
                       Year   : Positive;
                       Second : Natural := 0) is
   begin
      This.Enter;
      OS.Set_File_Last_Modify_Time_Stamp
        (Path, OS.GM_Time_Of (Year, 1, 1, 0, 0, Second));
   end Set_Date;

   ----------
   -- Unix --
   ----------

   function Unix (Command : String; Arguments : String) return Boolean is
      --  Run a command that is available only in Unix-like systems
      Program : OS.String_Access := OS.Locate_Exec_On_Path (Command);
      Args    : OS.Argument_List_Access :=
                  OS.Argument_String_To_List (Arguments);
      Success : Boolean := False;
   begin
      if OS.Directory_Separator = '/' and then OS."/=" (Program, null) then
         OS.Spawn (Program.all, Args.all, Success);
      end if;
      OS.Free (Program);
      OS.Free (Args);
      return Success;
   end Unix;

   --------------
   -- Finalize --
   --------------

   overriding procedure Finalize (This : in out Sandbox) is
   begin
      if This.Path /= "" then
         for File of This.Special loop
            --  Delete_Tree refuses to delete them
            declare
               Unused : Boolean;
            begin
               OS.Delete_File (File, Unused);
            end;
         end loop;
         for Folder of This.Locked loop
            declare
               Unused : constant Boolean := Unix ("chmod", "700 " & Folder);
            begin
               null;
            end;
         end loop;
         Dirs.Set_Directory (Bin_Dir);
         Dirs.Delete_Tree (To_String (This.Path));
         This.Path := Null_Unbounded_String;
      end if;
   end Finalize;

   --------------
   -- Add_Pipe --
   --------------

   function Add_Pipe (This : in out Sandbox;
                      Path : String) return Boolean is
   begin
      This.Enter;
      This.Special.Append (Path);
      return Unix ("mkfifo", Path);
   end Add_Pipe;

   -------------------
   -- Add_Hard_Link --
   -------------------

   function Add_Hard_Link (This     : in out Sandbox;
                           Path     : String;
                           Existing : String) return Boolean is
   begin
      This.Enter;
      return Unix ("ln", Existing & " " & Path);
   end Add_Hard_Link;

   -------------------
   -- Add_Soft_Link --
   -------------------

   function Add_Soft_Link (This   : in out Sandbox;
                           Path   : String;
                           Target : String) return Boolean is
   begin
      This.Enter;
      This.Special.Append (Path);
      return Unix ("ln", "-s " & Target & " " & Path);
   end Add_Soft_Link;

   ---------------------
   -- Make_Unreadable --
   ---------------------

   function Make_Unreadable (This : in out Sandbox;
                             Path : String) return Boolean
   is
      Search : Dirs.Search_Type;
   begin
      This.Enter;
      This.Locked.Append (Path);
      if Unix ("chmod", "000 " & Path) then
         Dirs.Start_Search (Search, Path, "");
         Dirs.End_Search (Search);
      end if;
      return False;
   exception
      when Dirs.Use_Error | Dirs.Name_Error =>
         return True;
   end Make_Unreadable;

   ------------
   -- Exists --
   ------------

   function Exists (This : in out Sandbox; Path : String) return Boolean is
   begin
      This.Enter;
      return Dirs.Exists (Path);
   end Exists;

   ----------
   -- Read --
   ----------

   function Read (Path : String) return String is
      --  Line ends are always a single LF, also in Windows
      use Ada.Streams.Stream_IO;
      File : File_Type;
   begin
      Open (File, In_File, Path);
      declare
         Text : String (1 .. Natural (Size (File)));
      begin
         String'Read (Stream (File), Text);
         Close (File);
         return AAA.Strings.Replace (Text, ASCII.CR & ASCII.LF,
                                     "" & ASCII.LF);
      end;
   end Read;

   ---------
   -- Run --
   ---------

   function Run (This      : in out Sandbox;
                 Arguments : String) return Integer
   is
      Args    : OS.Argument_List_Access :=
                  OS.Argument_String_To_List (Arguments);
      Success : Boolean;
      Code    : Integer;
   begin
      This.Enter;
      Assert (Dirs.Exists (Defol_Exe), "Missing: " & Defol_Exe);

      if Dirs.Exists (Default_Report) then
         Dirs.Delete_File (Default_Report);
      end if;

      OS.Spawn (Defol_Exe, Args.all, Output_File, Success, Code);
      Assert (Success, "Could not run " & Defol_Exe);
      OS.Free (Args);

      This.Output := To_Unbounded_String (Read (Output_File));
      Dirs.Delete_File (Output_File);

      return Code;
   end Run;

   ---------
   -- Run --
   ---------

   procedure Run (This      : in out Sandbox;
                  Arguments : String)
   is
      Code : constant Integer := This.Run (Arguments);
   begin
      if Code /= 0 then
         GNAT.IO.Put_Line (To_String (This.Output));
         raise Program_Error with
           "defol " & Arguments & " failed with code" & Code'Image;
      end if;
   end Run;

   ------------
   -- Output --
   ------------

   function Output (This : Sandbox) return String
   is (To_String (This.Output));

   -------------
   -- Printed --
   -------------

   function Printed (This : Sandbox; Words : String) return Boolean is
      use AAA.Strings;

      -------------
      -- Squeeze --
      -------------

      function Squeeze (Text : String) return String
      is (if Contains (Text, "  ")
          then Squeeze (Replace (Text, "  ", " "))
          else Trim (Text));

   begin
      return (for some Line of Vector'(Split (Output (This), ASCII.LF))
              => Squeeze (Line) = Words);
   end Printed;

   ------------------
   -- Report_Lines --
   ------------------

   function Report_Lines (This : in out Sandbox;
                          File : String := Default_Report)
                          return AAA.Strings.Vector
   is
      use AAA.Strings;
   begin
      This.Enter;

      return (if Dirs.Exists (File)
              then Split (Read (File), ASCII.LF)
              else Empty_Vector);
      --  It isn't created when there's nothing to report
   end Report_Lines;

   --------------
   -- Reported --
   --------------

   function Reported (This   : in out Sandbox;
                      Path   : String := "";
                      Word   : String := "";
                      File   : String := Default_Report) return Natural
   is
      use AAA.Strings;

      Native : String := Path;
   begin
      This.Enter;

      for Char of Native loop
         if Char = '/' then
            Char := OS.Directory_Separator;
         end if;
      end loop;

      return Count : Natural := 0 do
         for Line of This.Report_Lines (File) loop
            --  Lines are: KIND action numbers... path

            if Line /= ""
              and then
                (Word = ""
                 or else Contains (String'(" " & Line), " " & Word & " "))
              and then
                (Path = ""
                 or else Has_Suffix
                   (Line,
                    " " & To_String (This.Path)
                    & OS.Directory_Separator & Native))
            then
               Count := Count + 1;
            end if;
         end loop;
      end return;
   end Reported;

end Defol_Tests.Runs;

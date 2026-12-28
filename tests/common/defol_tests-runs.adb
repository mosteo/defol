with Ada.Command_Line;
with Ada.Directories;
with Ada.IO_Exceptions;
with Ada.Streams.Stream_IO;

with GNAT.IO;

package body Defol_Tests.Runs is

   package Dirs renames Ada.Directories;
   package OS renames GNAT.OS_Lib;

   use type AAA.Strings.Vector;

   function To_Vector (Text : String) return AAA.Strings.Vector
   renames AAA.Strings.To_Vector;

   Output_File : constant String := "output.txt";

   --  For commands in Windows

   Everyone : constant String := "*S-1-1-0";
   --  Its name depends on the language

   Mklink : constant AAA.Strings.Vector := To_Vector ("/c") & "mklink";

   Bin_Dir : constant String :=
     Dirs.Containing_Directory
       (Dirs.Full_Name (Ada.Command_Line.Command_Name));
   --  Where the tests are. Obtained before changing the current directory.

   Defol_Exe : constant String :=
     Dirs.Compose
       (Dirs.Compose
          (Dirs.Containing_Directory (Dirs.Containing_Directory (Bin_Dir)),
           "bin"),
        "defol" & (if On_Windows then ".exe" else ""));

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

   ----------------
   -- Write_File --
   ----------------

   procedure Write_File (Path, Content : String) is
      use Ada.Streams.Stream_IO;
      File : File_Type;
   begin
      Create (File, Out_File, Path);
      String'Write (Stream (File), Content);
      Close (File);
   end Write_File;

   --------------
   -- Add_File --
   --------------

   procedure Add_File (This    : in out Sandbox;
                       Path    : String;
                       Content : String)
   is
   begin
      This.Enter;
      if (for some Char of Path => Char = '/') then
         Dirs.Create_Path (Dirs.Containing_Directory (Path));
      end if;
      Write_File (Path, Content);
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

   ------------
   -- Native --
   ------------

   function Native (Path : String) return String
   is (AAA.Strings.Replace (Path, "/", "" & OS.Directory_Separator));

   -----------
   -- Spawn --
   -----------

   function Spawn (Program : String;
                   Args    : OS.Argument_List;
                   Output  : String := "") return Integer
   is
      --  Run a program, with its output going to a file if given, and return
      --  its exit code.

      Script : constant String := "spawn.cmd";
      --  GNAT.OS_Lib.Spawn garbles any arguments that aren't ASCII in Windows,
      --  so there we resort to a script.

      function Is_ASCII (Text : String) return Boolean
      is (for all Char of Text => Char in ASCII.NUL .. ASCII.DEL);

      -----------
      -- Quote --
      -----------

      function Quote (Text : String) return String
      is (if Is_ASCII (Text) and then not AAA.Strings.Contains (Text, " ")
          then Text
          else '"' & Text & '"');

      -------------
      -- Command --
      -------------

      function Command (Args : OS.Argument_List) return String
      is (if Args'Length = 0
          then ""
          else " " & Quote (Args (Args'First).all)
               & Command (Args (Args'First + 1 .. Args'Last)));

      ------------------
      -- Spawn_Script --
      ------------------

      function Spawn_Script return Integer is
         Cmd  : OS.String_Access := OS.Locate_Exec_On_Path ("cmd");
         Line : OS.Argument_List := (new String'("/c"), new String'(Script));
         End_Of_Line : constant String := ASCII.CR & ASCII.LF;
      begin
         Write_File
           (Script,
            "@chcp 65001 >nul" & End_Of_Line
            & "@" & Quote (Program) & Command (Args) & End_Of_Line);
         return Code : constant Integer := Spawn (Cmd.all, Line, Output) do
            Dirs.Delete_File (Script);
            OS.Free (Cmd);
            for Arg of Line loop
               OS.Free (Arg);
            end loop;
         end return;
      end Spawn_Script;

      Success : Boolean;
      Code    : Integer;
   begin
      if On_Windows and then (for some Arg of Args => not Is_ASCII (Arg.all))
      then
         return Spawn_Script;
      elsif Output = "" then
         return OS.Spawn (Program, Args);
      else
         OS.Spawn (Program, Args, Output, Success, Code);
         Assert (Success, "Could not run " & Program);
         return Code;
      end if;
   end Spawn;

   -------------
   -- Execute --
   -------------

   function Execute (Program   : String;
                     Arguments : AAA.Strings.Vector) return Boolean
   is
      --  Run a system command and say if it succeeded
      Path    : OS.String_Access := OS.Locate_Exec_On_Path (Program);
      Args    : OS.Argument_List (1 .. Natural (Arguments.Length));
      Last    : Natural := 0;
      Success : Boolean;
   begin
      Assert (OS."/=" (Path, null), "Missing program: " & Program);

      for Argument of Arguments loop
         Last := Last + 1;
         Args (Last) := new String'(Argument);
      end loop;

      Success := Spawn (Path.all, Args) = 0;

      OS.Free (Path);
      for Arg of Args loop
         OS.Free (Arg);
      end loop;

      return Success;
   end Execute;

   -------------
   -- Execute --
   -------------

   procedure Execute (Program   : String;
                      Arguments : AAA.Strings.Vector) is
   begin
      if not Execute (Program, Arguments) then
         raise Program_Error with
           "Failed: " & Program & " " & Arguments.Flatten;
      end if;
   end Execute;

   --------------
   -- Finalize --
   --------------

   overriding procedure Finalize (This : in out Sandbox) is

      ------------
      -- Unlock --
      ------------

      procedure Unlock (Path : String) is
         Unused : Boolean;
      begin
         if On_Windows then
            Unused := Execute ("icacls", To_Vector (Native (Path))
                               & "/remove:d" & Everyone);
            Unused := Execute ("attrib", To_Vector ("-R") & Native (Path));
         else
            Unused := Execute ("chmod", To_Vector ("700") & Path);
         end if;
      end Unlock;

      -----------------
      -- Delete_Link --
      -----------------

      procedure Delete_Link (Path : String) is
         --  Delete_Tree refuses to delete them, or worse, follows them
         Success : Boolean;
      begin
         OS.Delete_File (Path, Success);
         if not Success and then OS.Is_Directory (Path) then
            Dirs.Delete_Directory (Path);
            --  In Windows, links to folders are deleted like empty folders
         end if;
      end Delete_Link;

   begin
      if This.Path /= "" then
         for Path of This.Locked loop
            if Dirs.Exists (Path) then
               Unlock (Path);
            end if;
         end loop;
         for Path of This.Special loop
            Delete_Link (Path);
         end loop;
         Dirs.Set_Directory (Bin_Dir);
         Dirs.Delete_Tree (To_String (This.Path));
         This.Path := Null_Unbounded_String;
      end if;
   end Finalize;

   --------------
   -- Add_Pipe --
   --------------

   procedure Add_Pipe (This : in out Sandbox;
                       Path : String) is
   begin
      This.Enter;
      This.Special.Append (Path);
      Execute ("mkfifo", To_Vector (Path));
   end Add_Pipe;

   -------------------
   -- Add_Hard_Link --
   -------------------

   procedure Add_Hard_Link (This     : in out Sandbox;
                            Path     : String;
                            Existing : String) is
   begin
      This.Enter;
      if On_Windows then
         Execute ("cmd", Mklink & "/H" & Native (Path) & Native (Existing));
      else
         Execute ("ln", To_Vector (Existing) & Path);
      end if;
   end Add_Hard_Link;

   -------------------
   -- Add_Soft_Link --
   -------------------

   procedure Add_Soft_Link (This   : in out Sandbox;
                            Path   : String;
                            Target : String)
   is
      function Is_Folder return Boolean
      is (OS.Is_Directory
            (Dirs.Containing_Directory (Path) & "/" & Target));
      --  Windows has different links for files and folders
   begin
      This.Enter;
      This.Special.Append (Path);
      if On_Windows then
         Execute ("cmd",
                  (if Is_Folder then Mklink & "/D" else Mklink)
                  & Native (Path) & Native (Target));
      else
         Execute ("ln", To_Vector ("-s") & Target & Path);
      end if;
   end Add_Soft_Link;

   ---------------------
   -- Add_Folder_Link --
   ---------------------

   procedure Add_Folder_Link (This   : in out Sandbox;
                              Path   : String;
                              Target : String;
                              Kind   : Folder_Links) is
   begin
      This.Enter;
      case Kind is
         when Symbolic =>
            This.Add_Soft_Link (Path, Target);
         when Junction =>
            This.Special.Append (Path);
            Execute ("cmd", Mklink & "/J" & Native (Path)
                     & Dirs.Full_Name
                         (Dirs.Containing_Directory (Path) & "/" & Target));
            --  They always store an absolute path
      end case;
   end Add_Folder_Link;

   -----------------------
   -- Prevent_Deletions --
   -----------------------

   procedure Prevent_Deletions (This : in out Sandbox;
                                Path : String) is
   begin
      This.Enter;
      This.Locked.Append (Path);
      if On_Windows then
         --  Having either permission is enough to delete something: the one
         --  of its folder to delete contents, or its own one.
         Execute ("icacls", To_Vector (Native (Path))
                  & "/deny" & (Everyone & ":(DC)"));
         Execute ("icacls", To_Vector (Native (Path & "/*"))
                  & "/deny" & (Everyone & ":(DE)"));
      else
         Execute ("chmod", To_Vector ("555") & Path);
      end if;
   end Prevent_Deletions;

   --------------------
   -- Make_Read_Only --
   --------------------

   procedure Make_Read_Only (This : in out Sandbox;
                             Path : String) is
   begin
      This.Enter;
      This.Locked.Append (Path);
      if On_Windows then
         Execute ("attrib", To_Vector ("+R") & Native (Path));
      else
         Execute ("chmod", To_Vector ("444") & Path);
      end if;
   end Make_Read_Only;

   -----------------
   -- Is_Readable --
   -----------------

   function Is_Readable (Path : String) return Boolean is
      Search : Dirs.Search_Type;
      File   : Ada.Streams.Stream_IO.File_Type;
   begin
      if OS.Is_Directory (Path) then
         Dirs.Start_Search (Search, Path, "");
         return Readable : constant Boolean := Dirs.More_Entries (Search) do
            --  At least the folder itself should be found. In Windows, there's
            --  no other error.
            Dirs.End_Search (Search);
         end return;
      else
         Ada.Streams.Stream_IO.Open
           (File, Ada.Streams.Stream_IO.In_File, Path);
         Ada.Streams.Stream_IO.Close (File);
      end if;
      return True;
   exception
      when Ada.IO_Exceptions.Use_Error | Ada.IO_Exceptions.Name_Error =>
         return False;
   end Is_Readable;

   ---------------------
   -- Make_Unreadable --
   ---------------------

   procedure Make_Unreadable (This : in out Sandbox;
                              Path : String) is
   begin
      This.Enter;
      Assert (Is_Readable (Path), "Already unreadable: " & Path);
      This.Locked.Append (Path);
      if On_Windows then
         Execute ("icacls", To_Vector (Native (Path))
                  & "/deny" & (Everyone & ":(RD)"));
      else
         Execute ("chmod", To_Vector ("000") & Path);
      end if;
      if Is_Readable (Path) then
         raise Program_Error with
           "Still readable (is this running as root?): " & Path;
      end if;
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
      Args : OS.Argument_List_Access :=
               OS.Argument_String_To_List (Arguments);
      Code : Integer;
   begin
      This.Enter;
      Assert (Dirs.Exists (Defol_Exe), "Missing: " & Defol_Exe);

      if Dirs.Exists (Default_Report) then
         Dirs.Delete_File (Default_Report);
      end if;

      Code := Spawn (Defol_Exe, Args.all, Output_File);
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
   begin
      This.Enter;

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
                    & Native ("/" & Path)))
            then
               Count := Count + 1;
            end if;
         end loop;
      end return;
   end Reported;

end Defol_Tests.Runs;

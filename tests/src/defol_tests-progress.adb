pragma Alire_Test;

with AAA.Strings; use AAA.Strings;

with Defol_Tests.Runs;

procedure Defol_Tests.Progress is

   --  When not in a terminal, as is the case here, there must be no progress

   Box : Runs.Sandbox;

   Done : constant String := Character'Val (16#E2#)
                             & Character'Val (16#9C#)
                             & Character'Val (16#94#) & " ";
   --  A check mark in UTF-8 precedes the completed phases

   Line_End : constant String := "" & ASCII.LF;

   -----------
   -- Check --
   -----------

   procedure Check (Arguments : String) is
      Output : constant String :=
                 Replace (Box.Output, ASCII.CR & Line_End, Line_End);
   begin
      Assert (not Contains (Output, "" & ASCII.CR), Arguments);
      Assert (not Contains (Output, " " & Line_End), Arguments);
      Assert (not Contains (Output, "Enumerating"), Arguments);
      Assert (not Contains (Output, "[tasks:"), Arguments);
      Assert (not Contains (String'(Line_End & Output),
                            Line_End & Line_End & Done), Arguments);
   end Check;

   ---------
   -- Run --
   ---------

   procedure Run (Arguments : String;
                  Line      : String := Done & "Matching finished";
                  Files     : String := "2") is
      --  Besides the usual phases, the given line must be printed
   begin
      Box.Run (Arguments);
      Check (Arguments);
      Assert (Box.Printed (Done & "Enumerated 2 folders and "
                           & Files & " files"), Arguments);
      Assert (Box.Printed (Done & "Generated 1 file pairs"), Arguments);
      Assert (Box.Printed (Done & "Matching finished"), Arguments);
      Assert (Contains (Box.Output, "Completed search in "), Arguments);
      Assert (Contains (String'(Line_End & Box.Output), Line_End & Line),
              Arguments);
   end Run;

begin
   Box.Add_File ("keep/x", "0123456789");
   Box.Add_File ("target/x", "0123456789");

   Run ("keep target");
   Run ("--summary --map keep target");
   Run ("--delete-files keep target",
        Done & "Skipped deletion of 1 files and 0 folders with 0 errors");

   --  Warnings and errors are still shown, but only the latter if quiet

   Run ("keep target target", "Warning: Root '");
   if Box.Add_Pipe ("target/pipe") then
      Run ("keep target", "Warning: Ignoring special file: ");
   end if;
   Assert (Box.Run ("--quiet --report no/out keep target") = 1);
   Assert (Contains (Box.Output, "Error: Cannot create report file: no/out"));
   if Box.Add_Soft_Link ("link", "keep") then
      Assert (Box.Run ("--quiet link") = 1);
      Assert (Box.Printed ("ERROR: No valid roots to process"));
   end if;

   --  When quiet and without errors there is nothing at all

   Box.Run ("--quiet keep target");
   Assert (Box.Output = "", Box.Output);
   Assert (Box.Reported = 2);
   Box.Run ("--quiet keep target target");
   Assert (Box.Output = "", Box.Output);
   Box.Run ("--quiet --map keep target");
   Check ("--quiet --map");

   --  Finally, delete something

   Run ("--delete-files --dewit keep target",
        Done & "Deleted 1 files and 0 folders with 0 errors");
   Assert (not Box.Exists ("target/x"));
end Defol_Tests.Progress;

pragma Alire_Test;

with AAA.Strings; use AAA.Strings;

with Ada.Environment_Variables;

with Defol_Tests.Runs;

procedure Defol_Tests.Arguments is

   --  Arguments that would have no effect must be rejected, and also the width
   --  of the map.

   package Env renames Ada.Environment_Variables;

   Box : Runs.Sandbox;

   -------------
   -- Rejects --
   -------------

   procedure Rejects (Arguments, Reason : String) is
   begin
      Assert (Box.Run (Arguments) = 1, "Not rejected: " & Arguments);
      Assert (Contains (Box.Output, "Error: " & Reason),
              "Unexpected output: " & Box.Output);
      Assert (Box.Exists ("two/x"));
      Assert (not Box.Exists (Runs.Default_Report));
   end Rejects;

   ---------------
   -- Map_Width --
   ---------------

   function Map_Width (Arguments : String) return Natural is
   begin
      Box.Run ("-q --map " & Arguments);

      return Result : Natural := 0 do
         for Line of Vector'(Split (Replace (Box.Output, "" & ASCII.CR, ""),
                                    ASCII.LF))
         loop
            if Line /= "" and then Line (Line'First) in '+' | '|' then
               Assert (Result in 0 | Line'Length);
               Result := Line'Length;
            end if;
         end loop;
      end return;
   end Map_Width;

begin
   Box.Add_File ("one/x", "0123456789");
   Box.Add_File ("two/x", "0123456789");
   Box.Add_File ("three/x", "0123456789");

   --  Missing roots

   Rejects ("-i one", "--match-intra-tree requires multiple roots");
   Rejects ("-p one", "--target-primary requires multiple roots");
   Rejects ("--same-path one", "--same-path requires multiple roots");
   Rejects ("--summary one", "--summary requires multiple roots");
   Rejects ("--list-unmatched one",
            "--list-unmatched requires multiple roots");
   Rejects ("-o one", "--match-outsiders requires at least three roots");
   Rejects ("-o one two", "--match-outsiders requires at least three roots");
   Rejects ("-i one one", "--match-intra-tree requires multiple roots");

   --  Missing switches, even when giving the default value

   Rejects ("--dewit one two", "--dewit requires at least one of");
   Rejects ("--now --delete one two", "--now requires --dewit");
   Rejects ("--now --dewit --delete-dirs one two",
            "--now requires at least one of: --delete-files, --delete");
   Rejects ("--summary-depth 1 one two", "--summary-depth requires --summary");
   Rejects ("--map-style auto one two", "--map-style requires --map");
   Rejects ("--map-width 80 one two", "--map-width requires --map");
   Rejects ("--mark-older --no-report one two",
            "--no-report cannot be combined with --mark-older");

   --  When nothing is missing

   Box.Run ("-i one two");
   Box.Run ("-p one two");
   Box.Run ("-o one two three");
   Box.Run ("--summary --summary-depth 1 one two");
   Box.Run ("--map --map-style auto one two");

   --  Width of the map

   Rejects ("--map --map-width 0 one", "--map-width must be between 24 and");
   Rejects ("--map --map-width 23 one", "--map-width must be between 24 and");
   Rejects ("--map --map-width 401 one", "--map-width must be between 24 and");
   Assert (Box.Run ("--map --map-width wide one") = 1);

   Env.Set ("COLUMNS", "70");
   Assert (Map_Width ("one") = 70);
   Assert (Map_Width ("one two") = 70);
   for Width in 24 .. 45 loop
      Assert (Map_Width ("--map-width" & Width'Image & " one") = Width);
      Assert (Map_Width ("--map-width" & Width'Image & " one two") = Width);
   end loop;
   Assert (Map_Width ("--map-width 400 one two") = 400);

   --  The environment isn't something explicitly given, so it's adjusted

   Env.Set ("COLUMNS", "10");
   Assert (Map_Width ("one") = 24);
   Env.Set ("COLUMNS", "1000");
   Assert (Map_Width ("one") = 400);

   --  Finally, a valid combination that deletes

   Box.Run ("--now --dewit --delete-files one two");
   Assert (not Box.Exists ("two/x"));
end Defol_Tests.Arguments;

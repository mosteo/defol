pragma Alire_Test;

with AAA.Strings; use AAA.Strings;

with Defol_Tests.Runs;

procedure Defol_Tests.Same_Path is

   Data  : constant String := "some contents";
   Other : constant String := "more contents"; --  Same size

   Box : Runs.Sandbox;

   ---------------
   -- Check_Row --
   ---------------

   procedure Check_Row (Key, Left, Right : String) is
      --  Of the legend of the map
   begin
      for Line of Vector'(Split (Box.Output, ASCII.LF)) loop
         if Has_Prefix (Line, Key) and then Contains (Line, Left & " ")
           and then Has_Suffix (Trim (Line), " " & Right)
         then
            return;
         end if;
      end loop;

      raise Program_Error with
        "Missing in map: " & Key & " " & Left & " " & Right & ASCII.LF
        & Box.Output;
   end Check_Row;

begin
   Box.Add_File ("keep/a/x", Data);
   Box.Add_File ("keep/a/changed", Data);
   Box.Add_File ("target/a/x", Data);
   Box.Add_File ("target/b/x", Data);
   Box.Add_File ("target/a/changed", Other);

   --  By default, location doesn't matter

   Box.Run ("keep target");
   Assert (Box.Reported ("target/a/x", "dele") = 1);
   Assert (Box.Reported ("target/b/x", "dele") = 1);
   Assert (Box.Reported ("keep/a/changed", "keep") = 1);

   --  A different path is enough for --same-path but not for --namesake

   Box.Run ("--namesake keep target");
   Assert (Box.Reported ("target/a/x", "dele") = 1);
   Assert (Box.Reported ("target/b/x", "dele") = 1);
   Assert (Box.Reported ("keep/a/changed") = 0);

   for Extra of Vector'(To_Vector ("") & " --namesake") loop
      Box.Run ("--same-path keep target" & Extra);
      Assert (Box.Reported = 2);
      Assert (Box.Reported ("keep/a/x", "keep") = 1);
      Assert (Box.Reported ("target/a/x", "dele") = 1);
   end loop;

   Box.Run ("--same-path -p keep target");
   Assert (Box.Reported = 2);
   Assert (Box.Reported ("keep/a/x", "dele") = 1);
   Assert (Box.Reported ("target/a/x", "keep") = 1);

   --  Folder overlaps

   Box.Run ("-d 1 -r 0.01 keep target");
   Assert (Box.Reported ("target/b") > 0);
   Box.Run ("-d 1 -r 0.01 --same-path keep target");
   Assert (Box.Reported ("target/a") > 0);
   Assert (Box.Reported ("target/b") = 0);

   --  Map

   Box.Run ("--map --same-path keep target");
   Check_Row (".", "13 B", "26 B");
   Check_Row ("=", "13 B", "0 B");
   Check_Row ("#", "0 B", "13 B");

   --  Outsiders

   Box.Add_File ("third/b/x", Data);
   Box.Add_File ("third/c/x", Data);
   Box.Run ("--same-path keep target third");
   Assert (Box.Reported = 2);
   Box.Run ("--same-path -o keep target third");
   Assert (Box.Reported = 4);
   Assert (Box.Reported ("target/b/x") = 1);
   Assert (Box.Reported ("third/b/x") = 1);

   --  Files as roots

   Box.Run ("--same-path keep/a/x target/a/x");
   Assert (Box.Reported = 2);
   Box.Run ("--same-path keep target/a/x");
   Assert (Box.Reported = 0);

   --  Invalid combinations

   Assert (Box.Run ("--same-path keep") = 1);
   Assert (Contains (Box.Output, "requires multiple roots"));
   Assert (Box.Run ("--same-path keep keep") = 1);
   Assert (Box.Run ("--same-path -i keep target") = 1);
   Assert (Contains (Box.Output, "--match-intra-tree"));

   --  Deletions, for real

   Box.Add_File ("keep/full/y", "full");
   Box.Add_File ("target/full/y", "full");
   Box.Add_File ("target/moved/y", "full");
   Box.Run ("--same-path --delete --dewit keep target");
   Assert (Box.Exists ("keep/a/x"));
   Assert (Box.Exists ("keep/full/y"));
   Assert (not Box.Exists ("target/a/x"));
   Assert (Box.Exists ("target/a/changed"));
   Assert (Box.Exists ("target/b/x"));
   Assert (not Box.Exists ("target/full"));
   Assert (Box.Exists ("target/moved/y"));
end Defol_Tests.Same_Path;

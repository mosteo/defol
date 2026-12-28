pragma Alire_Test;

with AAA.Strings; use AAA.Strings;

with Ada.Strings.Fixed;

with Defol_Tests.Runs;

procedure Defol_Tests.Unreadable is

   --  Files that can't be read must never match, so they are never deleted

   use Ada.Strings.Fixed;

   Threshold : constant := 512; --  Above it, contents are read in parts

   -----------
   -- Check --
   -----------

   procedure Check (Size : Natural) is
      Box : Runs.Sandbox;

      ----------
      -- None --
      ----------

      procedure None (Arguments : String) is
         --  Nothing has a match and nothing is deleted
         Info : constant String := Arguments & " with size" & Size'Image;
      begin
         Box.Run ("-m 0 " & Arguments);
         Assert (Box.Reported = 0, Info);
         Assert (Contains (Box.Output, "Could not read bytes"), Info);
         Box.Run ("-m 0 --delete --dewit " & Arguments);
         for File of Vector'(Split ("one/a one/b two/c two/d", ' ')) loop
            Assert (Box.Exists (File), Info);
         end loop;
      end None;

   begin
      Box.Add_File ("one/a", Size * 'A');
      Box.Add_File ("two/c", Size * 'C');
      if not Box.Make_Unreadable ("one/a")
        or else not Box.Make_Unreadable ("two/c")
      then
         return; --  Unsupported
      end if;

      --  Alone against each other. The rest have another size.

      Box.Add_File ("one/b", (Size + 1) * 'B');
      Box.Add_File ("two/d", (Size + 2) * 'D');
      None ("one two");
      None ("-p one two");
      None ("-i one two");
      None ("one/a two/c");

      --  They don't prevent finding others, nor match those either

      Box.Add_File ("one/b", Size * 'C');
      None ("one two/c");
      Box.Add_File ("two/d", Size * 'C');
      Box.Run ("-m 0 --list-unmatched one two");
      Assert (Box.Reported = 3);
      Assert (Box.Reported ("one/b", "keep") = 1);
      Assert (Box.Reported ("two/d", "dele") = 1);
      Assert (Box.Reported ("two/c", "SKIPPED_IN_ANOTHER_TREE keep") = 1);
      Box.Run ("-m 0 --delete --dewit one two");
      Assert (Box.Exists ("two/c"));
      Assert (not Box.Exists ("two/d"));
   end Check;

begin
   Check (0);
   Check (1);
   Check (Threshold);
   Check (Threshold + 1);
   Check (10 * Threshold);
end Defol_Tests.Unreadable;

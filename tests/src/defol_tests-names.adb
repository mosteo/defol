pragma Alire_Test;

with AAA.Strings; use AAA.Strings;

with Defol_Tests.Runs;

procedure Defol_Tests.Names is

   --  Names with characters that may be troublesome

   -----------
   -- Check --
   -----------

   procedure Check (Name : String) is
      Box : Runs.Sandbox;

      Keep   : constant String := U ("guardar_ñ");
      Target : constant String := U ("対象");
      --  Also in the arguments

      Common : constant String := "/" & Name & "/" & Name;
      Unique : constant String := Target & "/" & Name & "/unique";
      Link   : constant String := Target & "/link to " & Name;
      Folder : constant String := Target & "/folder link to " & Name;
   begin
      Box.Add_File (Keep & Common, "something");
      Box.Add_File (Target & Common, "something");
      Box.Add_File (Unique, "different");
      Box.Add_Soft_Link (Link, "../" & Keep & Common);
      Box.Add_Soft_Link (Folder, "../" & Keep & "/" & Name);

      Box.Run ("--list-unmatched " & Keep & " " & Target);
      Assert (Box.Reported (Keep & Common, "keep") = 1, Name);
      Assert (Box.Reported (Target & Common, "dele") = 1, Name);
      Assert (Box.Reported (Unique, "UNMATCHED_IN_ANOTHER_TREE") = 1, Name);
      Assert (Box.Reported (Link, "SKIPPED_IN_ANOTHER_TREE") = 1, Name);
      Assert (Box.Reported (Folder, "SKIPPED_IN_ANOTHER_TREE") = 1, Name);

      Box.Run ("--same-path --delete --dewit " & Keep & " " & Target);
      Assert (Contains (Box.Output, " with 0 errors"), Name);
      Assert (Box.Exists (Keep & Common), Name);
      Assert (not Box.Exists (Target & Common), Name);
      Assert (Box.Exists (Unique), Name);
      Assert (Box.Exists (Link), Name);
      Assert (Box.Exists (Folder & "/" & Name), Name);
   end Check;

begin
   Check ("plain");
   Check ("with some spaces");
   Check (U ("canción"));
   Check (U ("日本語"));
   Check (U ("😀 mixed ñ"));
end Defol_Tests.Names;

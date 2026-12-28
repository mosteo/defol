pragma Alire_Test;

with AAA.Strings; use AAA.Strings;

with Defol_Tests.Runs;

with GNAT.IO;

procedure Defol_Tests.Failed_Deletions is

   --  Only what is really deleted must be counted as such

   Small : constant String := "0123456789";
   Other : constant String (1 .. 100)  := (others => 'o');
   Large : constant String (1 .. 2048) := (others => 'x');

   -----------
   -- Check --
   -----------

   procedure Check (Box     : Runs.Sandbox;
                    Closing : String;
                    Kind    : String;
                    Count   : String;
                    Space   : String) is
   begin
      if not Contains (Box.Output, Closing)
        or else not Box.Printed (Kind & Count)
        or else not Box.Printed (Space)
      then
         GNAT.IO.Put_Line (Box.Output);
         raise Program_Error with
           "Expected: " & Closing & "; " & Kind & Count & "; " & Space;
      end if;
   end Check;

   -----------
   -- Files --
   -----------

   procedure Files is
      Box : Runs.Sandbox;
   begin
      Box.Add_File ("keep/small", Small);
      Box.Add_File ("keep/large", Large);
      Box.Add_File ("target/free/small", Small);
      Box.Add_File ("target/locked/large", Large);
      Box.Prevent_Deletions ("target/locked");

      Box.Run ("--delete-files keep target");
      Check (Box,
             "Skipped deletion of 2 files and 0 folders with 0 errors",
             "Files that would be deleted by --delete-files: ", "2",
             "File space that would be freed: 2.0 KB");
      Assert (Box.Printed
              ("Deleting all files marked as 'dele' would free 2.0 KB."));

      Assert (Box.Run ("--delete-files --dewit keep target") = 1);
      Check (Box,
             "Deleted 1 files and 0 folders with 1 errors",
             "Files deleted by --delete-files: ", "1",
             "File space freed: 10 B");
      Assert (Contains (Box.Output, "Failed to delete "));
      Assert (not Box.Exists ("target/free/small"));
      Assert (Box.Exists ("target/locked/large"));
   end Files;

   -----------
   -- Quiet --
   -----------

   procedure Quiet is
      --  Errors must be shown anyway
      Box : Runs.Sandbox;
   begin
      Box.Add_File ("keep/small", Small);
      Box.Add_File ("target/small", Small);
      Box.Prevent_Deletions ("target");

      Box.Run ("-q --delete-files keep target");
      Assert (Box.Output = "", Box.Output);

      Assert (Box.Run ("-q --delete-files --dewit keep target") = 1);
      Assert (Contains (Box.Output, "Failed to delete "), Box.Output);
   end Quiet;

   -----------
   -- Links --
   -----------

   procedure Links is
      --  Nothing is freed as long as there's a link that couldn't be deleted
      Box : Runs.Sandbox;
   begin
      Box.Add_File ("keep/large", Large);
      Box.Add_File ("target/free/large", Large);
      Box.Add_File ("target/locked/small", Small);
      Box.Add_Hard_Link ("target/locked/large", "target/free/large");
      Box.Prevent_Deletions ("target/locked");

      Box.Run ("--delete-files keep target");
      Check (Box,
             "Skipped deletion of 2 files and 0 folders with 0 errors",
             "Files that would be deleted by --delete-files: ", "2",
             "File space that would be freed: 2.0 KB");

      Assert (Box.Run ("--delete-files --dewit keep target") = 1);
      Check (Box,
             "Deleted 1 files and 0 folders with 1 errors",
             "Files deleted by --delete-files: ", "1",
             "File space freed: 0 B");
   end Links;

   -------------
   -- Folders --
   -------------

   procedure Folders is
      Box : Runs.Sandbox;
   begin
      Box.Add_File ("keep/one/small", Small);
      Box.Add_File ("keep/two/large", Large);
      Box.Add_File ("keep/three/other", Other);
      Box.Add_File ("target/free/small", Small);
      Box.Add_File ("target/locked/large", Large);
      Box.Prevent_Deletions ("target/locked");

      --  This one can be emptied but not deleted

      Box.Add_File ("target/parent/folder/other", Other);
      Box.Prevent_Deletions ("target/parent");

      Box.Run ("-d 1 --delete-dirs keep target");
      Check (Box,
             "Skipped deletion of 0 files and 3 folders with 0 errors",
             "Folders that would be deleted by --delete-dirs: ", "3",
             "Folder space that would be freed: 2.1 KB");

      Assert (Box.Run ("-d 1 --delete-dirs --dewit keep target") = 1);
      Check (Box,
             "Deleted 0 files and 1 folders with 2 errors",
             "Folders deleted by --delete-dirs: ", "1",
             "Folder space freed: 110 B");
      Assert (not Box.Exists ("target/free"));
      Assert (Box.Exists ("target/locked/large"));
      Assert (Box.Exists ("target/parent/folder"));
      Assert (not Box.Exists ("target/parent/folder/other"));
   end Folders;

begin
   Files;
   Quiet;
   Links;
   Folders;
end Defol_Tests.Failed_Deletions;

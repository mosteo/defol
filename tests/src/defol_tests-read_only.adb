pragma Alire_Test;

with AAA.Strings; use AAA.Strings;

with Defol_Tests.Runs;

procedure Defol_Tests.Read_Only is

   --  Files that can't be modified can be deleted all the same

   Box : Runs.Sandbox;

   ---------
   -- Add --
   ---------

   procedure Add (Path : String) is
      --  In both trees, and read-only in the target
   begin
      Box.Add_File ("keep/" & Path, "contents of " & Path);
      Box.Add_File ("target/" & Path, "contents of " & Path);
      Box.Make_Read_Only ("target/" & Path);
   end Add;

   -------------
   -- Deletes --
   -------------

   procedure Deletes (Arguments : String; Paths : Vector) is
   begin
      Box.Run (Arguments & " --dewit keep target");
      Assert (Contains (Box.Output, " with 0 errors"), Box.Output);
      for Path of Paths loop
         Assert (not Box.Exists ("target/" & Path), Path);
         Assert (Box.Exists ("keep/" & Path), Path);
      end loop;
   end Deletes;

begin
   Add ("file");
   Deletes ("--delete-files", To_Vector ("file"));

   Add ("folder/one");
   Add ("folder/two");
   Deletes ("-d 1 --delete-dirs",
            To_Vector ("folder/one") & "folder/two" & "folder");

   --  As git does with its objects

   Add ("repo/.git/objects/one");
   Add ("repo/.git/objects/two");
   Add ("repo/file");
   Deletes ("--atomic-repos --delete",
            To_Vector ("repo/.git/objects/one")
            & "repo/.git/objects/two"
            & "repo/file");
end Defol_Tests.Read_Only;

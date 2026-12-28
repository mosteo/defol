pragma Alire_Test;

with AAA.Strings; use AAA.Strings;

with Defol_Tests.Runs;

procedure Defol_Tests.Empty_Files is

   --  Not all pairs of empty files are compared, as there might be too many.
   --  This must not change the results.

   Count : constant := 10; --  Files per folder

   ---------
   -- Add --
   ---------

   procedure Add (Box : in out Runs.Sandbox; Folder, Prefix : String) is
   begin
      for I in 1 .. Count loop
         Box.Add_File (Folder & "/" & Prefix & Trim (I'Image), "");
      end loop;
   end Add;

   ------------
   -- Expect --
   ------------

   procedure Expect (Box        : in out Runs.Sandbox;
                     Arguments  : String;
                     Keep, Dele : Natural) is
   begin
      Box.Run ("-m 0 --list-unmatched " & Arguments);
      Assert (Box.Reported (Word => "keep") = Keep, Arguments);
      Assert (Box.Reported (Word => "dele") = Dele, Arguments);
      Assert (Box.Reported (Word => "UNMATCHED_IN_ANOTHER_TREE") = 0);
      Assert (Contains (Box.Output, " in 1 sets out of"), Arguments);
   end Expect;

   ---------------------
   -- Different_Names --
   ---------------------

   procedure Different_Names is
      Box : Runs.Sandbox;
   begin
      Add (Box, "one", "a");
      Add (Box, "two/x", "b");
      Add (Box, "two/y", "c");
      Add (Box, "three", "d");

      Expect (Box, "one two", Count, 2 * Count);
      Assert (Contains (Box.Output, "Generated 29 file pairs"));
      --  One in each side is paired with all in the other, instead of 200
      Expect (Box, "-p one two", 2 * Count, Count);
      Expect (Box, "-i one two", Count, 2 * Count);
      Expect (Box, "one two three", Count, 3 * Count);
      Expect (Box, "-o one two three", Count, 3 * Count);
      Expect (Box, "-i one two three", Count, 3 * Count);

      --  A file given as root is the first one to be found

      Box.Add_File ("file", "");
      Expect (Box, "one file two", Count, 2 * Count + 1);
      Box.Add_File ("other", "");
      Expect (Box, "--same-path file other two/x/b1", 1, 2);

      Box.Run ("-m 0 two");
      Assert (Box.Reported (Word => "keep") = 1);
      Assert (Box.Reported (Word => "dele") = 2 * Count - 1);

      Box.Run ("-m 0 --namesake one two");
      Assert (Box.Reported = 0);

      --  None in the first tree

      Box.Add_File ("four/file", "not empty");
      Box.Run ("-m 0 four two three");
      Assert (Box.Reported = 0);
      Box.Run ("-m 0 -o four two three");
      Assert (Box.Reported = 3 * Count);

      Box.Run ("-m 0 --delete-files --dewit one two three");
      Assert (Box.Exists ("one/a1"));
      Assert (not Box.Exists ("two/x/b1"));
      Assert (not Box.Exists ("two/y/c10"));
      Assert (not Box.Exists ("three/d5"));
   end Different_Names;

   ----------------
   -- Same_Names --
   ----------------

   procedure Same_Names is
      --  In this case folders overlap, although nothing but names count
      Box : Runs.Sandbox;
   begin
      Add (Box, "one/x", "a");
      Add (Box, "one/y", "b");
      Add (Box, "two/x", "a");
      Add (Box, "two/y", "b");
      Add (Box, "two/z", "c");
      Expect (Box, "one two", 2 * Count, 3 * Count);

      Box.Run ("-m 0 --delete-dirs --dewit one two");
      Assert (Box.Exists ("one/x"));
      Assert (Box.Exists ("one/y"));
      Assert (not Box.Exists ("two/x"));
      Assert (not Box.Exists ("two/y"));
      Assert (Box.Exists ("two/z"));
   end Same_Names;

   ----------------
   -- Unreadable --
   ----------------

   procedure Unreadable (File : String) is
      --  This file can't be relied upon to find all the others
      Box : Runs.Sandbox;
   begin
      Box.Add_File ("one/a1", "");
      Box.Add_File ("one/a2", "");
      Add (Box, "two", "b");
      if not Box.Make_Unreadable (File) then
         return; --  Unsupported
      end if;
      Box.Run ("-m 0 one two");
      Assert (Box.Reported (Word => "keep") = 1);
      Assert (Box.Reported (Word => "dele") = Count);
   end Unreadable;

   ---------------
   -- Not_Empty --
   ---------------

   procedure Not_Empty is
      --  For files with contents all pairs are needed
      Box : Runs.Sandbox;
   begin
      Box.Add_File ("one/x", "a");
      Box.Add_File ("one/z", "b");
      for I in 1 .. 3 loop
         Box.Add_File ("two/p" & Trim (I'Image), "b");
         Box.Add_File ("two/q" & Trim (I'Image), "a");
      end loop;
      Box.Run ("one two");
      Assert (Box.Reported (Word => "keep") = 2);
      Assert (Box.Reported (Word => "dele") = 6);
   end Not_Empty;

begin
   Different_Names;
   Same_Names;
   Not_Empty;

   --  One of them has to be the first one found

   Unreadable ("one/a1");
   Unreadable ("one/a2");
end Defol_Tests.Empty_Files;

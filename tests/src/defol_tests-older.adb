pragma Alire_Test;

with AAA.Strings; use AAA.Strings;

with Defol_File_Ids;

with Defol_Tests.Runs;

with Interfaces;

procedure Defol_Tests.Older is

   --  Files to be deleted that are older than all their copies to be kept

   Data : constant String := "0123456789";

   ---------
   -- Add --
   ---------

   procedure Add (Box    : in out Runs.Sandbox;
                  Path   : String;
                  Year   : Positive;
                  Second : Natural := 0) is
   begin
      Box.Add_File (Path, Data);
      Box.Set_Date (Path, Year, Second);
   end Add;

   ------------
   -- Expect --
   ------------

   procedure Expect (Box       : in out Runs.Sandbox;
                     Count     : Natural;
                     Arguments : String)
   is
      --  Check the number of older files, with and without --mark-older, which
      --  must not change anything else in the report.
      Text  : constant String :=
                "older than all their copies marked as 'keep':";
      Lines : Natural;
      Dele  : Natural;

      ------------------
      -- Check_Places --
      ------------------

      procedure Check_Places (Lines : Vector) is
         --  Every mark must follow the usual line for the same file, and
         --  differ only in the first two columns.
      begin
         for I in Lines.First_Index .. Lines.Last_Index loop
            if Contains (Lines (I), " info ") then
               Assert (Tail (Lines (I), " info ")
                       = Tail (Lines (I - 1), " dele "),
                       Lines (I));
            end if;
         end loop;
      end Check_Places;

   begin
      Box.Run (Arguments);
      Lines := Box.Reported;
      Dele  := Box.Reported (Word => "dele");
      Assert (Contains (Box.Output, Text) = (Count > 0), Box.Output);
      Assert (Count = 0
              or else Contains
                (Box.Output, Text & Count'Image & " (list them with"),
              Box.Output);
      Assert (Box.Reported (Word => "info") = 0);

      Box.Run ("--mark-older " & Arguments);
      Assert (Contains (Box.Output, Text) = (Count > 0), Box.Output);
      Assert (Count = 0
              or else Contains (Box.Output, Text & Count'Image & "."),
              Box.Output);
      Assert (Box.Reported (Word => "info") = Count);
      Assert (Box.Reported (Word => "dele") = Dele);
      Assert (Box.Reported = Lines + Count);
      Check_Places (Box.Report_Lines);
   end Expect;

   Mark : constant String := "OLDER_IN_ANOTHER_TREE info";

   ---------------
   -- Two_Trees --
   ---------------

   procedure Two_Trees is
      Box : Runs.Sandbox;
   begin
      Add (Box, "keep/a", 2010);
      Add (Box, "target/old", 2009);
      Add (Box, "target/same", 2010);
      Add (Box, "target/new", 2011);

      Expect (Box, 1, "keep target");
      Assert (Box.Reported ("target/old", Mark) = 1);
      Assert (Box.Reported ("target/old", "MATCHED_IN_ANOTHER_TREE") = 1);

      --  When there are several copies to keep, only the oldest one matters

      Expect (Box, 0, "-p keep target");
      Add (Box, "keep/b", 2008);
      Expect (Box, 0, "keep target");
      Expect (Box, 1, "-p keep target");
      Assert (Box.Reported ("keep/b", "OLDER_IN_PRIMARY_TREE info") = 1);
      Add (Box, "keep/c", 2010);
      Expect (Box, 0, "keep target");

      --  There can be several files to delete

      Box.Set_Date ("target/old", 2006);
      Box.Set_Date ("target/new", 2007);
      Expect (Box, 2, "keep target");

      --  Without a report there's no use in suggesting the switch

      Box.Run ("--no-report keep target");
      Assert (Contains (Box.Output, "marked as 'keep': 2."));
      Box.Run ("--cleanup keep target");
      Assert (Contains (Box.Output, "marked as 'keep': 2."));

      --  Deletions aren't affected

      Box.Run ("--mark-older --delete --dewit keep target");
      Assert (Contains (Box.Output, "marked as 'keep': 2."));
      Assert (Box.Exists ("keep/a"));
      Assert (Box.Exists ("keep/b"));
      Assert (not Box.Exists ("target/old"));
      Assert (not Box.Exists ("target/same"));
      Assert (not Box.Exists ("target/new"));
   end Two_Trees;

   ---------------
   -- Precision --
   ---------------

   procedure Precision is
      use Defol_File_Ids;
      use Interfaces;

      function At_Date (Date : Integer_64) return Identity
      is (Known => True, Modified => Date, others => <>);

      First : constant Identity := At_Date (Integer_64'First);
      Last  : constant Identity := At_Date (Integer_64'Last);

      Box : Runs.Sandbox;
   begin
      --  Corrupt files may have any date

      Assert (Is_Older (First, Last));
      Assert (not Is_Older (Last, First));
      Assert (not Is_Older (First, First));
      Assert (not Is_Older (Last, Last));
      Assert (not Is_Older (First, At_Date (Integer_64'First + 2)));
      Assert (Is_Older (First, At_Date (Integer_64'First + 3)));
      Assert (not Is_Older (At_Date (Integer_64'Last - 2), Last));
      Assert (Is_Older (At_Date (Integer_64'Last - 3), Last));
      Assert (not Is_Older ((others => <>), Last));

      Add (Box, "keep/a", 2010, Second => 10);
      Add (Box, "target/a", 2010, Second => 8);
      Expect (Box, 0, "keep target");
      Box.Set_Date ("target/a", 2010, Second => 7);
      Expect (Box, 1, "keep target");
      Expect (Box, 0, "-p keep target");
      Expect (Box, 1, "keep/a target/a");
   end Precision;

   -----------------
   -- Other_Roots --
   -----------------

   procedure Other_Roots is
      Box : Runs.Sandbox;
   begin
      --  A single root, in which the first file is kept

      Add (Box, "one/a", 2010);
      Add (Box, "one/b", 2009);
      Add (Box, "one/c", 2011);
      Expect (Box, 1, "one");
      Assert (Box.Reported ("one/b", "OLDER_IN_PRIMARY_TREE info") = 1);

      --  Three of them, all in one match set

      Add (Box, "two/a", 2008);
      Add (Box, "three/a", 2012);
      Expect (Box, 1, "one two three");
      Assert (Box.Reported ("two/a", Mark) = 1);
      Expect (Box, 0, "-p one two three");

      --  Files that aren't in the first one

      Box.Add_File ("two/b", "only in others");
      Box.Add_File ("three/b", "only in others");
      Box.Set_Date ("two/b", 2010);
      Box.Set_Date ("three/b", 2010);
      Expect (Box, 1, "-o one two three");
   end Other_Roots;

   -----------
   -- Links --
   -----------

   procedure Links is
      Box : Runs.Sandbox;
   begin
      Add (Box, "keep/a", 2010);
      Add (Box, "target/a", 2009);
      if not Box.Add_Hard_Link ("target/b", "target/a") then
         return; --  Unsupported
      end if;
      Expect (Box, 2, "keep target");
      Assert (Box.Reported (Word => "LINKED_IN_ANOTHER_TREE dele") = 1);
      Assert (Box.Reported (Word => Mark) = 2);

      --  A link that remains has the same date

      Assert (Box.Add_Hard_Link ("keep/b", "target/a"));
      Expect (Box, 0, "keep target");
   end Links;

   ------------------
   -- Repositories --
   ------------------

   procedure Repositories is
      Box : Runs.Sandbox;
   begin
      Add (Box, "keep/a", 2010);
      Add (Box, "target/repo/a", 2008);
      Add (Box, "target/other/a", 2009);
      Box.Add_File ("target/repo/.git/config", "not a duplicate");
      Expect (Box, 2, "keep target");

      --  The one in the repository remains, and is the oldest one

      Expect (Box, 0, "--atomic-repos keep target");
      Box.Set_Date ("target/other/a", 2007);
      Expect (Box, 1, "--atomic-repos keep target");
      Assert (Box.Reported ("target/other/a", Mark) = 1);
   end Repositories;

begin
   Two_Trees;
   Precision;
   Other_Roots;
   Links;
   Repositories;
end Defol_Tests.Older;

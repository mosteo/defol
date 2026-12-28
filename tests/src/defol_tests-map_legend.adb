pragma Alire_Test;

with AAA.Strings; use AAA.Strings;

with Defol_Tests.Runs;

procedure Defol_Tests.Map_Legend is

   Box : Runs.Sandbox;

   ----------------
   -- Dele_Files --
   ----------------

   function Dele_Files return String
   --  Files to delete according to the report, folders excluded
   is (Trim (Natural'(Box.Reported (Word => "dele")
                      - Box.Reported (Word => "DIR_IN_PRIMARY_TREE dele")
                      - Box.Reported (Word => "DIR_IN_ANOTHER_TREE dele"))
             'Image));

begin
   Box.Add_File ("keep/same/x", "0123456789");
   Box.Add_File ("keep/same/y", "abc");
   Box.Add_File ("keep/other", "only here");
   Box.Add_File ("target/same/x", "0123456789");
   Box.Add_File ("target/same/y", "abc");
   Box.Add_File ("target/copies/x1", "0123456789");
   Box.Add_File ("target/copies/x2", "0123456789");
   Box.Add_File ("target/copies/empty", "");

   --  Two folders

   Box.Run ("-q --map -d 1 -r 0.01 keep target");
   Assert (Box.Printed ("KEEP TARGET"));
   Assert (Box.Printed (". unmatched 9 B 1 0 B 1"));
   Assert (Box.Printed ("of which skipped 0 B 0 0 B 1"));
   Assert (Box.Printed ("= matched, kept 13 B 2 0 B 0"));
   Assert (Box.Printed ("# matched, to be deleted 0 B 0 33 B 4"));
   Assert (Box.Printed ("total 22 B 3 33 B 5"));
   Assert (Dele_Files = "4");
   Assert (Contains (Box.Output, "#same#"));
   Assert (Contains (Box.Output, "+copies-"));
   --  Has only duplicates, but the empty file would remain

   Assert (not Contains (Box.Output, "all of it would be deleted"));
   Assert (Box.Reported ("target/same", "dele") = 1);

   --  UTF-8 characters, without any escape sequences

   Box.Run ("-q --map --map-style utf8 keep target");
   Assert (Box.Printed (U ("█ matched, to be deleted 0 B 0 33 B 4")));
   Assert (Contains (Box.Output, U ("┌█same█─")));
   Assert (Contains (Box.Output, U ("┌copies─")));
   Assert (Contains (Box.Output, U ("folders: ░kept░ █to be deleted█")));
   Assert (not Contains (Box.Output, "" & ASCII.ESC));
   Assert (Box.Run ("-q --map --map-style other keep target") = 1);

   --  Reversed

   Box.Run ("-q --map -p keep target");
   Assert (Box.Printed ("TARGET KEEP"));
   Assert (Box.Printed ("# matched, to be deleted 13 B 2 0 B 0"));
   Assert (Dele_Files = "2");

   --  Single folder

   Box.Run ("-q --map target");
   Assert (Box.Printed (". unmatched 3 B 2"));
   Assert (Box.Printed ("of which skipped 0 B 1"));
   Assert (Box.Printed ("= matched, kept 10 B 1"));
   Assert (Box.Printed ("# matched, to be deleted 20 B 2"));
   Assert (Box.Printed ("total 33 B 5"));
   Assert (Dele_Files = "2");

   --  Without skipped files there's nothing to say about them. Empty files are
   --  as good as any other when they are compared.

   Box.Add_File ("keep/empty", "");
   Box.Run ("-q --map -m 0 keep target");
   Assert (not Contains (Box.Output, "skipped"));
   Assert (Box.Printed ("# matched, to be deleted 0 B 0 33 B 5"));
   Assert (Contains (Box.Output, "#copies#"));
   Assert (Contains (Box.Output, "all of it would be deleted"));

   --  Special files prevent a full match everywhere

   if Runs.Has_Pipes then
      Box.Add_Pipe ("target/same/pipe");
      Box.Run ("-q --map --summary -m 0 -d 1 -r 0.01 keep target");
      Assert (Box.Printed ("13 B 3 13 B 2 0 B 0 0 B 1 99% same"));
      Assert (Box.Printed ("20 B 3 20 B 3 0 B 0 0 B 0 100% copies"));
      Assert (Box.Printed ("33 B 6 33 B 5 0 B 0 0 B 1 99% TOTAL"));
      Assert (Box.Printed ("of which skipped 0 B 0 0 B 1"));
      Assert (Contains (Box.Output, "+same-"));
      Assert (not Contains (Box.Output, "all of it would be deleted"));
      Assert (Box.Reported ("target/same", "keep") = 1);
      Assert (Box.Reported ("target/same", "dele") = 0);

      Box.Run ("-q -m 0 --delete-dirs --dewit keep target");
      Assert (Box.Exists ("target/same/x"));
   end if;
end Defol_Tests.Map_Legend;

pragma Alire_Test;

with AAA.Strings; use AAA.Strings;

with Defol_Tests.Runs;

procedure Defol_Tests.Atomic_Repos is

   Listed : constant String := "Nothing is to be deleted in these repos";

   Data   : constant String := "0123456789";

   ---------------
   -- Two_Trees --
   ---------------

   procedure Two_Trees is
      Box : Runs.Sandbox;

      ----------
      -- Both --
      ----------

      procedure Both (Path, Content : String) is
      begin
         Box.Add_File ("keep/" & Path, Content);
         Box.Add_File ("copy/" & Path, Content);
      end Both;

      ----------
      -- Dele --
      ----------

      function Dele (Path : String) return Boolean
      is (Box.Reported (Path, "dele") = 1
          and then Box.Reported (Path, "keep") = 0);

      ----------
      -- Kept --
      ----------

      function Kept (Path : String) return Boolean
      is (Box.Reported (Path, "dele") = 0
          and then Box.Reported (Path, "keep") > 0);

   begin
      Both ("loose", "loose");

      Both ("full/.git/HEAD", "full head");
      Both ("full/src/a", "full a");
      Both ("full/src/empty", "");

      Both ("part/.git/HEAD", "partial head");
      Both ("part/src/a", "partial a");
      Both ("part/src/deep/b", "partial b");
      Box.Add_File ("copy/part/new", "not elsewhere");

      --  The outer one is complete, but the inner one isn't
      Both ("outer/.hg/store", "outer store");
      Both ("outer/file", "outer file");
      Both ("outer/inner/.git", "gitdir: somewhere");
      Both ("outer/inner/file", "inner file");
      Box.Add_File ("copy/outer/inner/new", "neither elsewhere");

      --  Without the switch

      Box.Run ("-m 0 -d 1 keep copy");
      Assert (Dele ("copy/part/src/a"));
      Assert (Dele ("copy/part/src/deep"));
      Assert (Dele ("copy/outer/file"));
      Assert (not Contains (Box.Output, Listed));

      --  With it

      Box.Run ("--atomic-repos -m 0 -d 1 --summary keep copy");
      Assert (Dele ("copy/loose"));
      Assert (Dele ("copy/full/.git/HEAD"));
      Assert (Dele ("copy/full/src/a"));
      Assert (Dele ("copy/full/src/empty"));
      Assert (Dele ("copy/full/src"));
      Assert (Kept ("copy/part/.git/HEAD"));
      Assert (Kept ("copy/part/src/a"));
      Assert (Kept ("copy/part/src/deep/b"));
      Assert (Kept ("copy/part/src/deep"));
      Assert (Kept ("copy/outer/.hg/store"));
      Assert (Kept ("copy/outer/file"));
      Assert (Kept ("copy/outer/inner/file"));
      Assert (Contains (Box.Output, Listed));
      Assert (Contains (Box.Output, "part (1 of 4 files would remain)"));
      Assert (Contains (Box.Output, "outer (1 of 5 files would remain)"));
      Assert (not Contains (Box.Output, "inner ("));
      Assert (not Contains (Box.Output, "full ("));
      Assert (Contains (Box.Output, "matched 20,"));

      --  Spared files are matched, but kept

      Box.Run ("-q --atomic-repos -m 0 --map keep copy");
      Assert (Contains (Box.Output, "#full#"));
      Assert (Contains (Box.Output, "+part-"));

      --  Empty files are skipped by default

      Box.Run ("--atomic-repos keep copy");
      Assert (Dele ("copy/loose"));
      Assert (Kept ("copy/full/src/a"));
      Assert (Contains (Box.Output, "full (1 of 3 files would remain)"));

      --  In the primary tree everything has a match

      Box.Run ("--atomic-repos -m 0 -p keep copy");
      Assert (Dele ("keep/part/src/a"));
      Assert (Dele ("keep/outer/inner/file"));
      Assert (not Contains (Box.Output, Listed));

      --  Same as before, but matching only by path

      Box.Run ("--atomic-repos -m 0 --same-path keep copy");
      Assert (Dele ("copy/full/src/a"));
      Assert (Kept ("copy/part/src/a"));

      --  It can't work with immediate deletions

      Assert (Box.Run ("--atomic-repos --now --delete --dewit keep copy") = 1);
      Assert (Box.Exists ("copy/loose"));

      --  Actual deletions

      Box.Run ("--atomic-repos -m 0 -d 1 --delete-dirs --dewit keep copy");
      Assert (Box.Exists ("copy/part/src/deep/b"));
      Assert (not Box.Exists ("copy/full/src"));
      Box.Run ("--atomic-repos -m 0 -d 1 --delete --dewit keep copy");
      Assert (not Box.Exists ("copy/loose"));
      Assert (not Box.Exists ("copy/full/.git/HEAD"));
      Assert (Box.Exists ("copy/part/.git/HEAD"));
      Assert (Box.Exists ("copy/part/src/a"));
      Assert (Box.Exists ("copy/part/src/deep/b"));
      Assert (Box.Exists ("copy/outer/.hg/store"));
      Assert (Box.Exists ("copy/outer/inner/file"));
      Assert (Box.Exists ("keep/full/src/empty"));
   end Two_Trees;

   ----------------
   -- Root_Repos --
   ----------------

   procedure Root_Repos is
      --  The given folder itself is a repository
      Box : Runs.Sandbox;
   begin
      Box.Add_File ("keep/a", Data);
      Box.Add_File ("copy/.svn/x", Data);
      Box.Add_File ("copy/sub/y", Data);
      Box.Run ("--atomic-repos keep copy");
      Assert (Box.Reported (Word => "dele") = 2);

      Box.Add_File ("copy/sub/new", "something else");
      Box.Run ("--atomic-repos keep copy");
      Assert (Box.Reported (Word => "dele") = 0);
      Assert (Contains (Box.Output, "copy (1 of 3 files would remain)"));

      --  Links between files to be kept

      if Box.Add_Hard_Link ("copy/link", "copy/sub/y") then
         Box.Run ("--atomic-repos --summary keep copy");
         Assert (Box.Reported (Word => "dele") = 0);
         Assert (Contains (Box.Output, "freed 0" & ASCII.LF));
      end if;
   end Root_Repos;

   -----------------
   -- Single_Tree --
   -----------------

   procedure Single_Tree is
      Box : Runs.Sandbox;
   begin
      --  The first file in path order is the one kept

      Box.Add_File ("root/a/.git/x", Data);
      Box.Add_File ("root/a/y", "9876543210");
      Box.Add_File ("root/b/.git/x", Data);
      Box.Add_File ("root/b/y", "9876543210");
      Box.Add_File ("root/c/.git/x", Data);
      Box.Add_File ("root/c/y", "unique");
      Box.Add_File ("root/z", Data);

      Box.Run ("--atomic-repos root");
      Assert (Box.Reported (Word => "dele") = 3);
      Assert (Box.Reported ("root/b/.git/x", "dele") = 1);
      Assert (Box.Reported ("root/b/y", "dele") = 1);
      Assert (Box.Reported ("root/z", "dele") = 1);
      Assert (Contains (Box.Output, "c (1 of 2 files would remain)"));
      Assert (not Contains (Box.Output, "a (2 of 2"));

      --  A repository with duplicates only within itself stays as it is

      Box.Run ("--atomic-repos root/a");
      Assert (Box.Reported (Word => "dele") = 0);
      Box.Add_File ("root/a/x2", Data);
      Box.Run ("--atomic-repos root/a");
      Assert (Box.Reported (Word => "dele") = 0);
      Assert (Contains (Box.Output, "a (2 of 3 files would remain)"));

      --  Special files never match

      if Box.Add_Pipe ("root/b/pipe") then
         Box.Run ("--atomic-repos root");
         Assert (Box.Reported ("root/b/y", "keep") = 1);
         Assert (Contains (Box.Output, "b (1 of 3 files would remain)"));
      end if;
   end Single_Tree;

   ----------------
   -- Protection --
   ----------------

   procedure Protection is
      --  Every way of being a repository, and of having something that remains
      Box : Runs.Sandbox;

      ------------
      -- Copies --
      ------------

      procedure Copies (Repo : String) is
      begin
         Box.Add_File ("keep/" & Repo & "/file", Repo);
         Box.Add_File ("copy/" & Repo & "/file", Repo);
      end Copies;

      -----------
      -- Extra --
      -----------

      procedure Extra (Repo : String) is
      begin
         Box.Add_File ("copy/" & Repo & "/extra", "only in " & Repo);
      end Extra;

      -----------------
      -- Assert_Kept --
      -----------------

      procedure Assert_Kept (Repo : String) is
      begin
         Box.Run ("--atomic-repos -m 0 keep copy");
         Assert (Box.Reported ("copy/" & Repo & "/file", "keep") = 1, Repo);
         Assert (Contains (Box.Output, Repo & " (1 of")
                 or else Contains (Box.Output, Repo & " (2 of"), Repo);
      end Assert_Kept;

   begin
      --  As in submodules and worktrees
      Copies ("worktree");
      Box.Add_File ("copy/worktree/.git", "gitdir: elsewhere");
      Extra ("worktree");
      Assert_Kept ("worktree");

      Copies ("linked");
      if Box.Add_Soft_Link ("copy/linked/.git", "elsewhere") then
         Assert_Kept ("linked");
      end if;

      Copies ("with_link");
      Box.Add_File ("keep/with_link/.hg/x", "hg");
      Box.Add_File ("copy/with_link/.hg/x", "hg");
      Box.Run ("--atomic-repos keep copy");
      Assert (Box.Reported ("copy/with_link/file", "dele") = 1);
      if Box.Add_Soft_Link ("copy/with_link/link", "file") then
         Assert_Kept ("with_link");
      end if;

      Copies ("locked");
      Box.Add_File ("keep/locked/.svn/x", "svn");
      Box.Add_File ("copy/locked/.svn/x", "svn");
      Box.Add_File ("copy/locked/folder/file", "locked");
      Box.Run ("--atomic-repos keep copy");
      Assert (Box.Reported ("copy/locked/file", "dele") = 1);
      if Box.Make_Unreadable ("copy/locked/folder") then
         Assert_Kept ("locked");
      end if;

      --  When targeting the primary tree

      Box.Add_File ("keep/worktree/.git", "gitdir: elsewhere");
      Box.Run ("--atomic-repos -p keep copy");
      Assert (Box.Reported ("keep/worktree/file", "dele") = 1);
      Box.Add_File ("keep/worktree/new", "only in keep");
      Box.Run ("--atomic-repos -p keep copy");
      Assert (Box.Reported ("keep/worktree/file", "keep") = 1);
      Assert (Contains (Box.Output, "worktree (1 of 3 files"));

      --  When the only other copy is in a tree that isn't the primary

      Box.Add_File ("third/repo/.git/x", "third");
      Box.Add_File ("third/repo/y", "why");
      Box.Add_File ("second/x", "third");
      Box.Run ("--atomic-repos -o keep second third");
      Assert (Box.Reported ("third/repo/.git/x", "keep") = 1);
      Box.Add_File ("second/y", "why");
      Box.Run ("--atomic-repos -o keep second third");
      Assert (Box.Reported ("third/repo/.git/x", "dele") = 1);
      Assert (Box.Reported ("third/repo/y", "dele") = 1);
   end Protection;

begin
   Protection;
   Two_Trees;
   Root_Repos;
   Single_Tree;
end Defol_Tests.Atomic_Repos;

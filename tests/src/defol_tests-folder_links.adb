pragma Alire_Test;

with AAA.Strings; use AAA.Strings;

with Defol_Tests.Runs;

procedure Defol_Tests.Folder_Links is

   --  Whatever can be reached also through a link to a folder is not a copy,
   --  so it must not be deleted because of it.

   -----------
   -- Check --
   -----------

   procedure Check (Link, Target : String;
                    Kind         : Runs.Folder_Links;
                    Arguments    : String)
   is
      Box : Runs.Sandbox;

      Info : constant String :=
               Kind'Image & " " & Link & " --> " & Target & ": " & Arguments;
   begin
      Box.Add_File ("keep/both", "in both trees");
      Box.Add_File ("target/both", "in both trees");
      Box.Add_File ("keep/one", "only in keep");
      Box.Add_File ("keep/sub/deep", "also only in keep");
      Box.Add_File ("target/own/one", "only in target");
      Box.Add_File ("target/own/sub/deep", "also only in target");
      Box.Add_Folder_Link (Link, Target, Kind);

      Box.Run ("-m 0 -d 1 --delete --dewit " & Arguments);

      if Arguments = "." then
         Assert (Contains (Box.Output, " 1 symbolic links"), Info);
      end if;

      Assert (Box.Exists ("keep/both") or else Box.Exists ("target/both"),
              Info);
      Assert (Box.Exists ("keep/one"), Info);
      Assert (Box.Exists ("keep/sub/deep"), Info);
      Assert (Box.Exists ("target/own/one"), Info);
      Assert (Box.Exists ("target/own/sub/deep"), Info);
   end Check;

begin
   for Kind in Runs.Symbolic .. Runs.Last_Folder_Link loop
      for Arguments of Vector'(To_Vector ("keep target")
                               & "-p keep target"
                               & "-i keep target"
                               & "--same-path keep target"
                               & "--atomic-repos keep target"
                               & "target"
                               & ".")
      loop
         Check ("target/link", "../keep", Kind, Arguments);
         Check ("target/own/link", "../../keep/sub", Kind, Arguments);
         Check ("target/link", "own", Kind, Arguments);
         Check ("keep/link", "../target/own", Kind, Arguments);

         --  To a parent, which besides must not be followed forever

         Check ("target/own/link", "..", Kind, Arguments);
      end loop;
   end loop;
end Defol_Tests.Folder_Links;

with Interfaces;

package Defol_File_Ids is

   --  Find out if two paths lead to the same file

   type Identity is record
      Known  : Boolean := False;
      Device : Interfaces.Unsigned_64 := 0;
      Number : Interfaces.Unsigned_64 := 0; --  Unique in the device (inode)
      Links  : Interfaces.Unsigned_64 := 1;
      --  Hard links to the file, wherever they are

      Modified : Interfaces.Integer_64 := 0;
      --  In seconds. Not used to identify the file; it is here because it's
      --  obtained at the same time.
   end record;

   function Identify (Path : String) return Identity;
   --  Softlinks aren't followed. In case of error, Known will be False.

   function Same_File (L, R : Identity) return Boolean;
   --  False if any of the two is not known

   function Has_Links (This : Identity) return Boolean;
   --  True if there is more than one hard link

   function Is_Older (L, R : Identity) return Boolean;
   --  True if L was last modified before R. Differences that may be caused by
   --  the precision of some file systems don't count. False if any of the two
   --  is not known.

   function Precedes (L, R : Identity) return Boolean;
   --  For use in ordered containers. Only what identifies the file counts.

end Defol_File_Ids;

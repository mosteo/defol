with Interfaces.C;

package body Defol_File_Ids is

   use Interfaces;
   use type C.int;

   --------------
   -- Identify --
   --------------

   function Identify (Path : String) return Identity is

      function File_Identity (Path   : C.char_array;
                              Device : out Unsigned_64;
                              Number : out Unsigned_64;
                              Links  : out Unsigned_64) return C.int
        with Import, Convention => C, External_Name => "defol_file_identity";
      --  Returns 0 on success

      Result : Identity;
   begin
      if File_Identity
        (C.To_C (Path), Result.Device, Result.Number, Result.Links) = 0
      then
         Result.Known := True;
         return Result;
      else
         return (others => <>);
      end if;
   end Identify;

   ---------------
   -- Same_File --
   ---------------

   function Same_File (L, R : Identity) return Boolean
   is (L.Known and then R.Known
       and then L.Device = R.Device
       and then L.Number = R.Number);

   ---------------
   -- Has_Links --
   ---------------

   function Has_Links (This : Identity) return Boolean
   is (This.Known and then This.Links > 1);

   --------------
   -- Precedes --
   --------------

   function Precedes (L, R : Identity) return Boolean
   is (L.Device < R.Device
       or else (L.Device = R.Device and then L.Number < R.Number));

end Defol_File_Ids;

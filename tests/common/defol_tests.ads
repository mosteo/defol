with Ada.Strings.UTF_Encoding.Wide_Wide_Strings;

pragma Warnings (Off);

with Ada.Assertions; use Ada.Assertions;
--  Make Assert visible to children

with Defol;

pragma Warnings (On);

package Defol_Tests is

   function U (S          : Wide_Wide_String;
               Output_BOM : Boolean := False) return String
               renames Ada.Strings.UTF_Encoding.Wide_Wide_Strings.Encode;
   --  To UTF-8

end Defol_Tests;

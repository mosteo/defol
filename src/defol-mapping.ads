generic
package Defol.Mapping is

   --  Visual view of the duplicated data

   procedure Print_Map (Mode : Defol_Treemap.Modes);
   --  Print to stdout the map of the only root, or of the first two roots
   --  side by side. To be used once matching is complete.

end Defol.Mapping;

package Pdp11.Hardware.CRT is

   type RGB_Signal is access Word_32;
   type Raster_Signal is access Word_8;

   function Create
     (Raster : Raster_Signal;
      RGB    : RGB_Signal)
      return Reference;

end Pdp11.Hardware.CRT;

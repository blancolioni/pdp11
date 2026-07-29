with Pdp11.Hardware.CRT;

package body Pdp11.Devices.VIC_II is

   subtype Parent is Pdp11.Devices.Instance;

   subtype Register_Address is Address_Type range 8#000# .. 8#077#;

   type Register_Array is array (Register_Address) of Word_8;

   Read_Mask  : constant Register_Array := [others => 8#377#];
   Write_Mask : constant Register_Array := [others => 8#377#];

   type Instance is new Parent with
      record
         Bus    : Pdp11.Addressable.Addressable_Reference;
         Rs     : Register_Array := [others => 0];
         CRT    : Pdp11.Hardware.Reference;
         Raster : Pdp11.Hardware.CRT.Raster_Signal := new Word_8'(0);
         Signal : Pdp11.Hardware.CRT.RGB_Signal    := new Word_32'(0);
         X, Y   : Word_16 := 0;
         Acc    : Pdp11.ISA.Microsecond_Duration := 0.0;
      end record;

   type Reference is access all Instance'Class;

   overriding function Name (This : Instance) return String
   is ("vic-ii");

   overriding procedure Tick
     (This    : in out Instance;
      Elapsed : ISA.Microsecond_Duration;
      Handler : not null access Interrupt_Handler'Class);

   overriding procedure Get_Word_8
     (This    : in out Instance;
      Address : Address_Type;
      Value   : out Word_8);

   overriding procedure Set_Word_8
     (This    : in out Instance;
      Address : Address_Type;
      Value   : Word_8);

   ----------------
   -- Get_Word_8 --
   ----------------

   overriding procedure Get_Word_8
     (This    : in out Instance;
      Address : Address_Type;
      Value   : out Word_8)
   is
   begin
      Value := This.Rs (Address) and Read_Mask (Address);
   end Get_Word_8;

   ----------
   -- Load --
   ----------

   function Load
     (Command : Command_Line.Device_Command_Line'Class;
      Bus     : not null access
        Pdp11.Addressable.Root_Addressable_Type'Class)
      return Pdp11.Devices.Reference
   is
      pragma Unreferenced (Command);
      Raster : constant Pdp11.Hardware.CRT.Raster_Signal := new Word_8'(0);
      Signal : constant Pdp11.Hardware.CRT.RGB_Signal    := new Word_32'(0);
      CRT    : constant Pdp11.Hardware.Reference :=
                 Pdp11.Hardware.CRT.Create (Raster, Signal);
      This : constant Reference := new Instance'
        (Pdp11.Devices.Parent with
         Priority => 5,
         Vector   => 8#210#,
         Base     => 8#150_000#,
         Bound    => 8#150_100#,
         Bus      => Pdp11.Addressable.Addressable_Reference (Bus),
         Rs       => [others => 0],
         CRT      => CRT,
         Raster   => Raster,
         Signal   => Signal,
         X        => 0,
         Y        => 0,
         Acc      => 1.0);
   begin
      return Pdp11.Devices.Reference (This);
   end Load;

   ----------------
   -- Set_Word_8 --
   ----------------

   overriding procedure Set_Word_8
     (This    : in out Instance;
      Address : Address_Type;
      Value   : Word_8)
   is
   begin
      This.Rs (Address) :=
        (This.Rs (Address / 2) and not Write_Mask (Address / 2))
        or (Value and Write_Mask (Address / 2));
   end Set_Word_8;

   ----------
   -- Tick --
   ----------

   overriding procedure Tick
     (This    : in out Instance;
      Elapsed : ISA.Microsecond_Duration;
      Handler : not null access Interrupt_Handler'Class)
   is
      use Pdp11.ISA;
      Total : constant Microsecond_Duration := Elapsed + This.Acc;
      CRT   : Microsecond_Duration := 1.0;
   begin
      while CRT <= Total loop
         This.Signal.all := 181 + 256 * (94 + 256 * 108);
         This.CRT.Tick (1.0);
         CRT := CRT + 1.0;
      end loop;
      This.Acc := 1.0 + Total - CRT;
   end Tick;

end Pdp11.Devices.VIC_II;

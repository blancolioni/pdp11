with Ada.Streams.Stream_IO;

package body Pdp11.Devices.RL01 is

   Base_Address       : constant := 8#174400#;
   Bound_Address      : constant := 8#174407#;

   CS : constant := 0;
   BA : constant := 1;
   DA : constant := 2;
   MP : constant := 3;

   CRDY_Bit : constant := 2 ** 7;
   DRDY_Bit : constant := 2 ** 0;
   ERR_Bit  : constant := 2 ** 15;
   OPI_Bit  : constant := 2 ** 10;

   Error_Bits : constant Word_16 := 8#176000#;

   type Function_Type is
     (No_Operation, Write_Check, Get_Status, Seek,
      Read_Header, Write_Data, Read_Data, Read_No_Check);

   RL01_Cylinders : constant := 256;
   RL02_Cylinders : constant := 512;
   Head_Count     : constant := 2;
   Sector_Count   : constant := 40;
   Sector_Words   : constant := 128;
   Sector_Bytes   : constant := Sector_Words * 2;

   --  drive status word returned by Get Status: lock on,
   --  brush home, heads out; bit 7 is the drive type
   Drive_Status    : constant Word_16 := 8#000035#;
   Drive_Type_RL02 : constant Word_16 := 2 ** 7;

   subtype Parent is Pdp11.Devices.Instance;

   subtype Register_Address is Address_Type range 0 .. 3;

   type Register_Array is array (Register_Address) of Word_16;

   subtype Disk_Path is String (1 .. 64);

   subtype Silo_Index is Natural range 0 .. 3;

   type Silo_Array is array (1 .. 3) of Word_16;

   type Instance
     (Cylinders : Word_16;
      Last      : Ada.Streams.Stream_Element_Offset)
   is new Parent with
      record
         Rs        : Register_Array := [CS => CRDY_Bit + DRDY_Bit,
                                        others => 0];
         Pending   : Function_Type := No_Operation;
         Busy      : Boolean := False;
         Wait_Time : Pdp11.ISA.Microsecond_Duration := 0.0;
         Cylinder  : Word_16 := 0;
         Head      : Word_16 := 0;
         Silo      : Silo_Array := [others => 0];
         Silo_Next : Silo_Index := 0;
         Bus       : Pdp11.Addressable.Addressable_Reference;
         Image     : Ada.Streams.Stream_Element_Array (1 .. Last);
         Path      : Disk_Path;
      end record;

   type Reference is access all Instance'Class;

   overriding function Name (This : Instance) return String
   is (if This.Cylinders = RL02_Cylinders then "rl02" else "rl01");

   overriding procedure Tick
     (This    : in out Instance;
      Elapsed : ISA.Microsecond_Duration;
      Handler : not null access Interrupt_Handler'Class);

   overriding procedure Get_Word_16
     (This    : in out Instance;
      Address : Address_Type;
      Value   : out Word_16);

   overriding procedure Set_Word_16
     (This    : in out Instance;
      Address : Address_Type;
      Value   : Word_16);

   procedure Execute (This : in out Instance'Class);

   procedure Transfer
     (This  : in out Instance'Class;
      Write : Boolean);

   procedure Set_Error
     (This : in out Instance'Class;
      Bits : Word_16);

   -------------
   -- Execute --
   -------------

   procedure Execute (This : in out Instance'Class) is
   begin
      case This.Pending is
         when No_Operation | Write_Check =>
            null;

         when Get_Status =>
            This.Rs (MP) :=
              Drive_Status
              + (if This.Cylinders = RL02_Cylinders
                 then Drive_Type_RL02 else 0);
            This.Silo_Next := 0;

         when Seek =>
            declare
               Diff      : constant Word_16 := This.Rs (DA) / 128;
               Outward   : constant Boolean :=
                             This.Rs (DA) / 4 mod 2 = 1;
            begin
               This.Head := This.Rs (DA) / 16 mod 2;
               if Outward then
                  This.Cylinder :=
                    Word_16'Min
                      (This.Cylinder + Diff, This.Cylinders - 1);
               elsif Diff <= This.Cylinder then
                  This.Cylinder := This.Cylinder - Diff;
               else
                  This.Cylinder := 0;
               end if;
            end;

         when Read_Header =>
            This.Silo :=
              [1 => This.Cylinder * 128 + This.Head * 64,
               2 => 0,
               3 => 0];
            This.Silo_Next := 1;

         when Write_Data =>
            This.Transfer (Write => True);

         when Read_Data | Read_No_Check =>
            This.Transfer (Write => False);

      end case;
   end Execute;

   -----------------
   -- Get_Word_16 --
   -----------------

   overriding procedure Get_Word_16
     (This    : in out Instance;
      Address : Address_Type;
      Value   : out Word_16)
   is
      Register : constant Register_Address := Address / 2;
   begin
      if Register = MP and then This.Silo_Next in Silo_Array'Range then
         Value := This.Silo (This.Silo_Next);
         if This.Silo_Next < Silo_Array'Last then
            This.Silo_Next := This.Silo_Next + 1;
         else
            This.Silo_Next := 0;
         end if;
      else
         Value := This.Rs (Register);
      end if;
   end Get_Word_16;

   ----------
   -- Load --
   ----------

   function Load
     (Command : Command_Line.Device_Command_Line'Class;
      Bus     : not null access
        Pdp11.Addressable.Root_Addressable_Type'Class)
      return Pdp11.Devices.Reference
   is
      use Ada.Streams, Ada.Streams.Stream_IO;
      Is_RL02   : constant Boolean := Command.Command = "rl02";
      Cylinders : constant Word_16 :=
                    (if Is_RL02 then RL02_Cylinders else RL01_Cylinders);
      Store     : constant Stream_Element_Offset :=
                    Stream_Element_Offset (Cylinders)
                    * Head_Count * Sector_Count * Sector_Bytes;
      File      : File_Type;
      Path      : constant String := Command.Argument (1);
      This      : constant Reference := new Instance'
        (Pdp11.Devices.Parent with
         Cylinders => Cylinders,
         Last      => Store,
         Priority  => 5,
         Vector    => 8#160#,
         Base      => Base_Address,
         Bound     => Bound_Address,
         Bus       => Pdp11.Addressable.Addressable_Reference (Bus),
         Image     => [others => 0],
         Path      => [others => ' '],
         others    => <>);
   begin
      This.Path (1 .. Path'Length) := Path;

      declare
         Length : Stream_Element_Offset;
      begin
         Open (File, In_File, Path);
         Read (File, This.Image, Length);
         Close (File);
      end;

      return Pdp11.Devices.Reference (This);
   end Load;

   ---------------
   -- Set_Error --
   ---------------

   procedure Set_Error
     (This : in out Instance'Class;
      Bits : Word_16)
   is
   begin
      This.Rs (CS) := This.Rs (CS) or Bits or ERR_Bit;
   end Set_Error;

   -----------------
   -- Set_Word_16 --
   -----------------

   overriding procedure Set_Word_16
     (This    : in out Instance;
      Address : Address_Type;
      Value   : Word_16)
   is
      Register : constant Register_Address := Address / 2;
   begin
      if Register = CS then
         --  writing the control/status register with controller
         --  ready clear initiates the requested function
         This.Rs (CS) :=
           (Value and not (CRDY_Bit + DRDY_Bit + Error_Bits))
           + DRDY_Bit;
         This.Pending := Function_Type'Val (Value / 2 mod 8);
         This.Busy := True;
         This.Wait_Time :=
           (case This.Pending is
               when Seek                     => 55_000.0,
               when Read_Data | Write_Data
                  | Read_No_Check
                  | Write_Check              => 12_500.0,
               when others                   => 100.0);
      else
         This.Rs (Register) := Value;
         if Register = MP then
            This.Silo_Next := 0;
         end if;
      end if;
   end Set_Word_16;

   ----------
   -- Tick --
   ----------

   overriding procedure Tick
     (This    : in out Instance;
      Elapsed : ISA.Microsecond_Duration;
      Handler : not null access Interrupt_Handler'Class)
   is
      pragma Unreferenced (Handler);
      use type Pdp11.ISA.Microsecond_Duration;
   begin
      if not This.Busy then
         return;
      end if;

      if Elapsed < This.Wait_Time then
         This.Wait_Time := This.Wait_Time - Elapsed;
         return;
      end if;

      This.Wait_Time := 0.0;
      This.Busy := False;
      This.Execute;
      This.Rs (CS) := This.Rs (CS) or CRDY_Bit;
   end Tick;

   --------------
   -- Transfer --
   --------------

   procedure Transfer
     (This  : in out Instance'Class;
      Write : Boolean)
   is
      use Ada.Streams;
      Sector   : constant Word_16 := This.Rs (DA) mod 64;
      Head     : constant Word_16 := This.Rs (DA) / 64 mod 2;
      Cylinder : constant Word_16 := This.Rs (DA) / 128;
      Count    : constant Natural :=
                   Natural ((not This.Rs (MP)) + 1);
   begin
      if Sector >= Sector_Count
        or else Cylinder >= This.Cylinders
      then
         This.Set_Error (OPI_Bit);
         return;
      end if;

      declare
         A : Stream_Element_Offset :=
               ((Stream_Element_Offset (Cylinder) * Head_Count
                 + Stream_Element_Offset (Head)) * Sector_Count
                + Stream_Element_Offset (Sector)) * Sector_Bytes
               + 1;
         M : Word_16 := This.Rs (BA);
      begin
         for I in 1 .. Count loop
            if A + 1 > This.Image'Last then
               This.Set_Error (OPI_Bit);
               exit;
            end if;

            if Write then
               declare
                  W : Word_16;
               begin
                  This.Bus.Get_Word_16 (Address_Type (M), W);
                  This.Image (A) := Stream_Element (W mod 256);
                  This.Image (A + 1) := Stream_Element (W / 256);
               end;
            else
               This.Bus.Set_Word_16
                 (Address_Type (M),
                  Word_16 (This.Image (A))
                  + 256 * Word_16 (This.Image (A + 1)));
            end if;

            A := A + 2;
            M := M + 2;
         end loop;

         This.Rs (BA) := M;
         This.Rs (MP) := 0;
      end;
   end Transfer;

end Pdp11.Devices.RL01;

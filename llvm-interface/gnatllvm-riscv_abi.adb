------------------------------------------------------------------------------
--                             G N A T - L L V M                            --
--                                                                          --
--                     Copyright (C) 2013-2026, AdaCore                     --
--                                                                          --
-- This is free software;  you can redistribute it  and/or modify it  under --
-- terms of the  GNU General Public License as published  by the Free Soft- --
-- ware  Foundation;  either version 3,  or (at your option) any later ver- --
-- sion.  This software is distributed in the hope  that it will be useful, --
-- but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN- --
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public --
-- License for  more details.  You should have  received  a copy of the GNU --
-- General  Public  License  distributed  with  this  software;   see  file --
-- COPYING3.  If not, go to http://www.gnu.org/licenses for a complete copy --
-- of the license.                                                          --
------------------------------------------------------------------------------

with Einfo.Utils; use Einfo.Utils;
with Snames;      use Snames;
with Stand;       use Stand;

with GNATLLVM.Codegen;      use GNATLLVM.Codegen;
with GNATLLVM.Conversions;  use GNATLLVM.Conversions;
with GNATLLVM.Environment;  use GNATLLVM.Environment;
with GNATLLVM.Exprs;        use GNATLLVM.Exprs;
with GNATLLVM.GLType;       use GNATLLVM.GLType;
with GNATLLVM.Instructions; use GNATLLVM.Instructions;
with GNATLLVM.Records;      use GNATLLVM.Records;
with GNATLLVM.Types;        use GNATLLVM.Types;

package body GNATLLVM.RISCV_ABI is

   XLEN : constant := 64;
   --  We only support the LP64* ABIs for now

   function Return_Registers return Register_Budget;
   --  Determine the register budget for return values based on the ABI

   procedure Consume_Integer
     (Budget : in out Register_Budget; Size : ULL);
   --  Consume integer registers for a record of the given size. If Size is
   --  greater than 2*XLEN, consume a single register for the pointer.

   function Byte_Buffer
     (GT : GL_Type; Passing : Record_Passing; Name : String) return GL_Value;
   --  Create a stack-allocated, zero-initialized byte array of appropriate
   --  size.

   function Slot_Address
     (Buf : GL_Value; GT : GL_Type; Item : Slot) return GL_Value;
   --  Create a pointer to the place in the byte buffer Buf where the value for
   --  slot Item needs to be stored. GT is the record type that's being
   --  reconstructed.

   function Load_Slot
     (Buf : GL_Value; GT : GL_Type; Item : Slot) return GL_Value;

   procedure Store_Slot
     (Buf : GL_Value; GT : GL_Type; Item : Slot; Val : GL_Value);
   --  Store the slot value Val at the right offset of the byte buffer Buf
   --  according to the slot definition Item. GT is the record type that's
   --  being reconstructed.

   function Extension_Attribute_Kind (Kind : Extension_Kind) return unsigned;
   --  Return the LLVM enum attribute ID for Kind

   function Applies_To_C return Boolean is
     (not Emit_C and then not Decls_Only
      and then Is_RISCV64_Target
      and then ABI.all in "lp64" | "lp64f" | "lp64d");

   function Applies (E : Subprogram_Type_Or_Kind_Id) return Boolean is
     ((Applies_To_C and then Convention (E) = Convention_C)
      or else Is_Variadic (E));

   function Is_Variadic (E : Subprogram_Type_Or_Kind_Id) return Boolean is
     (Applies_To_C and then Convention (E) in Convention_C_Variadic
      and then (Ekind (E) = E_Subprogram_Type or else Is_Imported (E)));

   ------------------------
   -- Variadic_Promotion --
   ------------------------

   function Variadic_Promotion (GT : GL_Type) return GL_Type is
      MD : constant MD_Type :=
        (if Is_Padded_GL_Type (GT)
         then Type_Of (Primitive_GL_Type (GT))
         else Type_Of (GT));
   begin
      if Is_Discrete_Type (GT) and then Is_Integer (MD)
        and then Get_Scalar_Size (MD) < 32
      then
         return Int_32_GL_Type;
      elsif Is_Float (MD) and then Float_Bits (MD) < 64 then
         return Full_GL_Type (Standard_Long_Float);
      else
         return GT;
      end if;
   end Variadic_Promotion;

   function Classify_Integer_Extension
     (GT : GL_Type) return Integer_Extension
   is
      MD : constant MD_Type := Type_Of (GT);

   begin
      if not Is_Discrete_Type (GT) or else not Is_Integer (MD)
        or else Get_Scalar_Size (MD) >= XLEN
      then
         return No_Extension;
      end if;

      --  The ABI widens narrow integers according to signedness up to 32 bits
      --  and then sign-extends to XLEN, including unsigned 32-bit values.

      return (if Get_Scalar_Size (MD) = 32
                   or else not Is_Unsigned_For_Convert (GT)
              then Sign_Extension else Zero_Extension);
   end Classify_Integer_Extension;

   function Extension_Attribute_Kind (Kind : Extension_Kind) return unsigned is
      Name : constant String :=
        (if Kind = Sign_Extension then "signext" else "zeroext");

   begin
      return Get_Enum_Attribute_Kind_For_Name (Name, Name'Length);
   end Extension_Attribute_Kind;

   procedure Add_Integer_Extension_Attribute
     (V         : Value_T;
      Index     : Attribute_Index_T;
      Kind      : Extension_Kind;
      Call_Site : Boolean := False)
   is
      Attr : constant Attribute_T := Create_Enum_Attribute
        (Get_Global_Context, Extension_Attribute_Kind (Kind), 0);

   begin
      if Call_Site then
         Add_Call_Site_Attribute (V, Index, Attr);
      else
         Add_Attribute_At_Index (V, Index, Attr);
      end if;
   end Add_Integer_Extension_Attribute;

   procedure Copy_Integer_Extension_Attributes
     (Func, Call_Inst : Value_T; Arg_Count : Nat)
   is
      Kind_ID : unsigned;
      Attr    : Attribute_T;

   begin
      if Applies_To_C then

         --  LLVM uses index 0 for the result and 1 for the first parameter.

         for Kind in Extension_Kind loop
            Kind_ID := Extension_Attribute_Kind (Kind);
            for Index in 0 .. Arg_Count loop
               Attr := Get_Enum_Attribute_At_Index
                 (Func, unsigned (Index), Kind_ID);
               if Attr /= null then
                  Add_Call_Site_Attribute (Call_Inst, unsigned (Index), Attr);
               end if;
            end loop;
         end loop;
      end if;
   end Copy_Integer_Extension_Attributes;

   function Argument_Registers return Register_Budget is
     (GPRs => 8,
      FPRs => (if ABI.all = "lp64" then 0 else 8),
      FLEN => (if    ABI.all = "lp64f" then 32
               elsif ABI.all = "lp64d" then 64 else 0));

   function Return_Registers return Register_Budget is
      Budget : Register_Budget := Argument_Registers;
   begin
      Budget.GPRs := 2;
      Budget.FPRs := Nat'Min (Budget.FPRs, 2);
      return Budget;
   end Return_Registers;

   procedure Consume_Integer
     (Budget : in out Register_Budget; Size : ULL) is
   begin
      Budget.GPRs := Budget.GPRs -
        Nat'Min (Budget.GPRs, (if Size in XLEN + 1 .. 2 * XLEN then 2 else 1));
   end Consume_Integer;

   procedure Consume_Registers
     (Budget : in out Register_Budget; MD : MD_Type) is
   begin
      if Is_Float (MD) and then Float_Bits (MD) <= Budget.FLEN
        and then Budget.FPRs > 0
      then
         Budget.FPRs := Budget.FPRs - 1;
      else
         Consume_Integer (Budget, Get_Type_Size (MD));
      end if;
   end Consume_Registers;

   ---------------------
   -- Classify_Record --
   ---------------------

   function Classify_Record
     (GT       : GL_Type;
      Budget   : in out Register_Budget;
      Is_Fixed : Boolean := True) return Record_Passing
   is
      Size   : constant ULL    := Get_Type_Size (GT);
      Result : Record_Passing;

      GPRs   : Nat             := 0;
      FPRs   : Nat             := 0;
      --  Register accounting for the Flatten function below

      function Flatten
        (Field_GT : GL_Type; Offset : ULL := 0; Width : Nat := 0)
         return Boolean;
      --  Determine whether a value of type Field_GT can be flattened and
      --  passed in registers according to the Hardware Floating-Point Calling
      --  Convention. On success, Result contains the expected passing
      --  configuration, and GPRs/FPRs reflect the number of required
      --  registers. In recursive calls (for record fields or array elements),
      --  Offset is the bit offset into the root object, and Width is the
      --  bitfield width, if any.

      function Flatten
        (Field_GT : GL_Type; Offset : ULL := 0; Width : Nat := 0)
         return Boolean
      is
         MD         : constant MD_Type := Type_Of (Field_GT);
         Field_Size : constant ULL     :=
           (if Is_Nonnative_Type (Field_GT) then 0
            else Get_Type_Size (Field_GT));
         TE         : constant Type_Kind_Id := Full_Etype (Field_GT);
      begin
         --  Handle some easy cases first

         if Is_Nonnative_Type (Field_GT) then
            return False;
         elsif Field_Size = 0 then
            return True;
         elsif Is_Unchecked_Union (Field_GT) then
            return False;
         elsif Is_Padded_GL_Type (Field_GT) then
            return Flatten (Primitive_GL_Type (Field_GT), Offset, Width);

         --  For records, handle some easy cases and then check each field
         --  recursively.

         elsif Is_Record_Type (Field_GT) then
            if Has_Discriminants (TE) then
               return False;
            end if;

            declare
               F          : Opt_Record_Field_Kind_Id :=
                 First_Component_Or_Discriminant (TE);
            begin
               while Present (F) loop
                  if not Present (Get_Field_Info (F))
                    or else not Known_Static_Component_Bit_Offset (F)
                  then
                     return False;
                  end if;

                  declare
                     F_GT : constant GL_Type := Field_Type (F);
                     Bits : constant ULL := Get_Type_Size (F_GT);
                     Pos  : constant ULL :=
                       ULL (UI_To_Unsigned_64 (Component_Bit_Offset (F)));
                     W    : constant ULL :=
                       (if Known_Static_Esize (F)
                        then ULL (UI_To_Unsigned_64 (Esize (F))) else Bits);
                  begin
                     if W = 0 and then Bits /= 0 then

                        --  The ABI says that zero-length bitfields are ignored
                        --  during flattening. Note, however, that Clang falls
                        --  back to the Integer Calling Convention if a
                        --  zero-length bitfield is mixed with two fields for
                        --  which a slot has been allocated (maybe based on an
                        --  old draft of the ABI?). See
                        --  RISCVABIInfo::detectFPCCEligibleStructHelper in
                        --  clang/lib/CodeGen/Targets/RISCV.cpp.

                        null;
                     elsif Is_Integer (Type_Of (F_GT))
                       and then (W /= Bits or else Is_Bitfield (F))
                     then
                        --  We use the base integer type for the ABI slot, with
                        --  only the stored bits used to populate it.

                        if W > XLEN or else not Flatten
                          (Base_GL_Type (F_GT), Offset + Pos, Nat (W))
                        then
                           return False;
                        end if;
                     elsif W /= Bits or else not Flatten (F_GT, Offset + Pos)
                     then
                        return False;
                     end if;
                  end;

                  Next_Component_Or_Discriminant (F);
               end loop;
            end;

            return True;

         --   For arrays, handle some easy cases and then check each element
         --   recursively.

         elsif Is_Array_Type (Field_GT) and then Is_Fixed_Array (MD) then
            declare
               Comp : constant GL_Type := Full_Component_GL_Type (Field_GT);
               Step : constant ULL     := Get_Type_Size (Comp);
            begin
               if Step = 0 then
                  return True;
               elsif Field_Size mod Step /= 0 then
                  return False;
               end if;

               for J in ULL range 0 .. Field_Size / Step - 1 loop
                  if not Flatten (Comp, Offset + J * Step) then
                     return False;
                  end if;
               end loop;

               return True;
            end;

         --  If we've already filled two slots, this one is going to exceed
         --  what we're allowed to use.

         elsif Result.Count = 2 then
            return False;

         --  Floats and integers of appropriate size can be passed in
         --  registers.

         elsif Is_Float (MD) and then Float_Bits (MD) <= Budget.FLEN
           and then Offset mod ULL (BPU) = 0 and then Width = 0
         then
            FPRs := FPRs + 1;
         elsif Is_Integer (MD) and then GPRs = 0
           and then (Width /= 0 or else Int_Bits (MD) <= XLEN)
         then
            GPRs := 1;

         --  Otherwise, we need to fall back to the Integer Calling Convention

         else
            return False;
         end if;

         --  Populate a new slot for our field in Result

         Result.Count := Result.Count + 1;
         Result.Slots (Result.Count) :=
           (MD     => (if    Is_Integer (MD) and then Int_Bits (MD) > XLEN
                       then  Int_Ty (Nat'(XLEN))
                       elsif Is_Integer (MD) and then Int_Bits (MD) < Width
                       then  Int_Ty (Width)
                       else  MD),
            Offset => Offset,
            Width  => (if Is_Integer (MD) and then Width = 0
                          and then Offset mod ULL (BPU) /= 0
                       then Int_Bits (MD) else Width));
         return True;
      end Flatten;

   begin
      --  The easy case: Zero-size structs are ignored.

      if Size = 0 then
         return (Kind => Ignored, others => <>);

      --  If we can use floating-point registers, try to fit the (flattened)
      --  record's fields into one FPR, two FPRs, or one FPR and one GPR.

      elsif Is_Fixed and then Budget.FPRs > 0 and then Flatten (GT)
        and then FPRs > 0 and then FPRs <= Budget.FPRs
        and then GPRs <= Budget.GPRs
      then
         Budget.FPRs := Budget.FPRs - FPRs;
         Budget.GPRs := Budget.GPRs - GPRs;
         Result.Kind := Expanded;

         --  A record representation clause can reorder components

         if Result.Count = 2
           and then Result.Slots (1).Offset > Result.Slots (2).Offset
         then
            declare
               First : Slot;
            begin
               First := Result.Slots (1);
               Result.Slots (1) := Result.Slots (2);
               Result.Slots (2) := First;
            end;
         end if;

         return Result;
      end if;

      --  Otherwise, use the Integer Calling Convention. Keep track of GPRs
      --  used by named arguments for subsequent floating-point classification.
      --  Bookkeeping doesn't matter anymore once we reach the variadic
      --  arguments because the ABI says that they can never use the Hardware
      --  Floating-Point Calling Convention.

      if Is_Fixed then
         Consume_Integer (Budget, Size);
      end if;

      --  Now compute the type to coerce to. We use a single value to represent
      --  the entire record, except in the indirect case, where the value is a
      --  pointer. For example, a record with XLEN < Size <= 2*XLEN is
      --  represented at XLEN=64 as either a single i128 or an array of two
      --  i64, depending on the record's alignment requirements. LLVM then
      --  handles the allocation of argument registers or stack slots for us.

      Result := (Kind => Coerced, Count => 1, others => <>);

      if Size <= XLEN then
         Result.Slots (1).MD := Int_Ty (Nat'(XLEN));
      elsif Size > 2 * XLEN then
         Result.Kind := Indirect;
         Result.Slots (1).MD := Pointer_Type (Type_Of (GT));
      elsif Nat'(Get_Type_Alignment (GT)) >= 2 * XLEN then
         Result.Slots (1).MD := Int_Ty (Nat'(2 * XLEN));
      else
         Result.Slots (1).MD := Array_Type (Int_Ty (Nat'(XLEN)), 2);
      end if;

      return Result;
   end Classify_Record;

   -----------------
   -- Byte_Buffer --
   -----------------

   function Byte_Buffer
     (GT : GL_Type; Passing : Record_Passing; Name : String) return GL_Value
   is
      Size : constant ULL :=
        ULL'Max (Get_Type_Size_In_Bytes (GT),
                 (if Passing.Kind = Coerced
                  then Get_Type_Size_In_Bytes (Passing.Slots (1).MD) else 0));
      Align : constant Nat := Nat'Max (XLEN, Get_Type_Alignment (GT));
      Buf   : constant GL_Value :=
        Array_Alloca (SSI_GL_Type, Size_Const_Int (Size), Align => Align,
                      Name => Name);
   begin
      --  A coercion may be wider than the record. Initialize the extra bytes
      --  as well as any bytes needed for bitfield insertion.

      Build_MemSet (Buf, Const_Null (SSI_GL_Type), Size_Const_Int (Size),
                   To_Bytes (Alignment (Buf)), Is_Volatile => False);
      return Buf;
   end Byte_Buffer;

   ------------------
   -- Slot_Address --
   ------------------

   function Slot_Address
     (Buf : GL_Value; GT : GL_Type; Item : Slot) return GL_Value
   is
      Byte_Offset : constant ULL      := Item.Offset / ULL (BPU);
      Offset      : constant Nat      := Nat (Item.Offset mod ULL (BPU));
      MD          : constant MD_Type  :=
        (if Item.Width = 0 then Item.MD
         else Int_Ty (((Item.Width + Offset + BPU - 1) / BPU) * BPU));
      Ptr         : constant GL_Value :=
        (if Byte_Offset = 0 then Buf
         else GEP (SSI_GL_Type, Buf, (1 => Size_Const_Int (Byte_Offset))));
      Result      : GL_Value          :=
        G_Is_Relationship (Ptr, GT, Reference_To_Unknown, Unknown_MD => MD);
   begin
      Set_Aliases_All (Result);
      return Result;
   end Slot_Address;

   -----------------
   -- Load_Slot --
   -----------------

   function Load_Slot
     (Buf : GL_Value; GT : GL_Type; Item : Slot) return GL_Value
   is
      V      : GL_Value          := Load (Slot_Address (Buf, GT, Item));
      Offset : constant ULL      := Item.Offset mod ULL (BPU);
      Bits   : constant MD_Type  := Type_Of (V);
   begin
      if Item.Width = 0 then
         return V;
      end if;

      if Offset /= 0 then
         V := L_Shr (V, G (Const_Int (+Bits, Offset, False),
                           GT, Bits, Unknown));
      end if;

      if Int_Bits (Bits) /= Item.Width then
         V := Trunc_To_Relationship (V, Int_Ty (Item.Width), Unknown);
      end if;

      if Int_Bits (Item.MD) /= Item.Width then
         V := Z_Ext_To_Relationship (V, Item.MD, Unknown);
      end if;

      return V;
   end Load_Slot;

   ----------------
   -- Store_Slot --
   ----------------

   procedure Store_Slot
     (Buf : GL_Value; GT : GL_Type; Item : Slot; Val : GL_Value)
   is
      Ptr    : constant GL_Value := Slot_Address (Buf, GT, Item);
      Offset : constant ULL      := Item.Offset mod ULL (BPU);
      Bits   : constant MD_Type  := Designated_Type_Of (Ptr);
      V      : GL_Value          := Val;
   begin
      --  The easy case: If we're not storing part of a bitfield, we can just
      --  emit a store instruction.

      if Item.Width = 0 then
         Store (Val, Ptr);
         return;
      end if;

      --  In the bitfield case, we first truncate to remove extraneous bits
      --  from the slot's value. Then we zero-extend to the target width to
      --  enable merging the value with bitwise OR. Shift if necessary, and
      --  finally merge into the (zero-initialized) buffer.

      if Int_Bits (Item.MD) /= Item.Width then
         V := Trunc_To_Relationship (V, Int_Ty (Item.Width), Unknown);
      end if;

      if Int_Bits (Bits) /= Item.Width then
         V := Z_Ext_To_Relationship (V, Bits, Unknown);
      end if;

      if Offset /= 0 then
         V := Shl (V, G (Const_Int (+Bits, Offset, False), GT, Bits, Unknown),
                   Allow_Overflow => True);
      end if;

      Store (Build_Or (V, Load (Ptr)), Ptr);
   end Store_Slot;

   -------------------------
   -- Record_Result --
   -------------------------

   function Record_Result
     (E : Subprogram_Type_Or_Kind_Id) return Record_Passing
   is
   begin
      if RISCV_ABI.Applies (E) then
         declare
            GT     : constant GL_Type := Full_GL_Type (E);
            Budget : Register_Budget  := Return_Registers;
         begin
            if Is_Record_Type (GT) and then not Is_Nonnative_Type (GT) then
               return Classify_Record (GT, Budget);
            end if;
         end;
      end if;

      return No_Record_Passing;
   end Record_Result;

   -----------------
   -- Pack_Record --
   -----------------

   function Pack_Record
     (V : GL_Value; Passing : Record_Passing; N : Node_Id)
      return GL_Value_Array
   is
      GT     : constant GL_Type := Related_Type (V);
      Values : GL_Value_Array (1 .. Passing.Count);

   begin
      case Passing.Kind is
         when Ignored =>
            null;

         when Indirect =>
            Values (1) := Allocate_For_Type (GT, N => N, V => V,
                                             Name => "bycopy");
         when Coerced | Expanded =>
            declare
               Buf : constant GL_Value := Byte_Buffer (GT, Passing, "bycopy");
            begin
               Emit_Assignment (G_Is_Ref (Buf, GT), Value => V);
               for J in Values'Range loop
                  Values (J) := Load_Slot (Buf, GT, Passing.Slots (J));
               end loop;
            end;

         when Unchanged =>
            raise Program_Error;
      end case;

      return Values;
   end Pack_Record;

   -------------------
   -- Unpack_Record --
   -------------------

   function Unpack_Record
     (GT      : GL_Type;
      Passing : Record_Passing;
      Values  : GL_Value_Array;
      Name    : String := "") return GL_Value
   is
   begin
      case Passing.Kind is
         when Ignored =>
            return Get_Undef (GT);

         when Indirect =>
            return Values (Values'First);

         when Coerced | Expanded =>

            --  Allocate a sufficiently large byte buffer, store the values at
            --  the right offsets inside it, and finally reinterpret the buffer
            --  as a value of our record type.

            declare
               Buf : constant GL_Value := Byte_Buffer (GT, Passing, Name);
            begin
               for J in 1 .. Passing.Count loop
                  Store_Slot (Buf, GT, Passing.Slots (J),
                              Values (Values'First + J - 1));
               end loop;

               return G_Is_Ref (Buf, GT);
            end;

         when Unchanged =>
            raise Program_Error;
      end case;
   end Unpack_Record;

   function Coerced_Return_Type (Passing : Record_Passing) return MD_Type is
     (if Passing.Count = 1 then Passing.Slots (1).MD
      else Build_Struct_Type ((1 => Passing.Slots (1).MD,
                               2 => Passing.Slots (2).MD),
                              Field_Names => (1 .. 2 => No_Name)));

   function Pack_Return
     (V : GL_Value; Passing : Record_Passing; N : Node_Id) return GL_Value
   is
      Values : constant GL_Value_Array := Pack_Record (V, Passing, N);
   begin
      if Passing.Count = 1 then
         return Values (1);
      else
         declare
            MD  : constant MD_Type  := Coerced_Return_Type (Passing);
            Ret : constant GL_Value :=
              G (LLVM.Core.Get_Undef (+MD), Related_Type (V), MD, Unknown);
         begin
            return Insert_Value (Insert_Value (Ret, Values (1), 0),
                                 Values (2), 1);
         end;
      end if;
   end Pack_Return;

   function Unpack_Return
     (GT : GL_Type; V : GL_Value; Passing : Record_Passing) return GL_Value
   is
      Values : GL_Value_Array (1 .. Passing.Count);
   begin
      if Passing.Count = 1 then
         Values (1) := V;
      else
         for J in Values'Range loop
            Values (J) :=
              G (Extract_Value (IR_Builder, +V, unsigned (J - 1), ""),
                 GT, Passing.Slots (J).MD, Unknown);
         end loop;
      end if;

      return Unpack_Record (GT, Passing, Values, "result");
   end Unpack_Return;

end GNATLLVM.RISCV_ABI;

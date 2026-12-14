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

with GNATLLVM.GLValue; use GNATLLVM.GLValue;
with GNATLLVM.MDType;  use GNATLLVM.MDType;

package GNATLLVM.RISCV_ABI is

   --  This package implements the calling convention aspects of the RISC-V
   --  ABI, currently limited to the 64-bit ABIs (see
   --  https://riscv-non-isa.github.io/riscv-elf-psabi-doc).

   type Register_Budget is record
      GPRs : Nat := 8;
      FPRs : Nat := 0;
      FLEN : Nat := 0;
   end record;
   --  Available general-purpose and floating-point registers, and the ABI
   --  width of the floating-point registers.

   type Passing_Kind is
     (Unchanged,
      --  Pass as is

      Ignored,
      --  Don't pass at all. This is used for zero-size records.

      Coerced,
      --  Coerce to the slot's MD_Type. This allows us to make use of LLVM's
      --  existing handling of large integers and arrays (which are passed by
      --  component); we would otherwise have to deal with stack allocations
      --  and register/stack splits ourselves.

      Expanded,
      --  Pass in registers. We use this for records which are flattened
      --  according to the Hardware Floating-Point Calling Convention.

      Indirect);
      --  Move to memory and pass the address

   type Slot is record
      MD     : MD_Type := No_MD_Type;
      Offset : ULL     := 0;
      Width  : Nat     := 0;
   end record;
   --  Offset and Width are in bits. Width is only set for a bitfield.

   type Slot_Array is array (Nat range <>) of Slot;

   type Record_Passing is record
      Kind  : Passing_Kind := Unchanged;
      Count : Nat range 0 .. 2 := 0;
      Slots : Slot_Array (1 .. 2);
   end record;
   --  Description of how to pass a record according to the ABI

   No_Record_Passing : constant Record_Passing := (others => <>);

   function Applies_To_C return Boolean;
   --  True if the target uses one of the C ABIs handled by this package

   function Applies (E : Subprogram_Type_Or_Kind_Id) return Boolean;
   --  True if E is handled by this package

   function Is_Variadic (E : Subprogram_Type_Or_Kind_Id) return Boolean;
   --  True for a variadic C import or designated subprogram type handled by
   --  this package.

   function Variadic_Promotion (GT : GL_Type) return GL_Type;
   --  Apply the C default argument promotions to a by-value unnamed formal.
   --  These are promotions that the C standard mandates; they're not specific
   --  to the RISC-V ABI.

   type Integer_Extension is (No_Extension, Sign_Extension, Zero_Extension);

   subtype Extension_Kind is Integer_Extension
     range Sign_Extension .. Zero_Extension;

   function Classify_Integer_Extension
     (GT : GL_Type) return Integer_Extension;
   --  Determine how to extend an integer argument or return value, if at all

   procedure Add_Integer_Extension_Attribute
     (V         : Value_T;
      Index     : Attribute_Index_T;
      Kind      : Extension_Kind;
      Call_Site : Boolean := False);
   --  Apply a classified extension to a function or call site

   procedure Copy_Integer_Extension_Attributes
     (Func, Call_Inst : Value_T; Arg_Count : Nat)
     with Pre => Present (Is_A_Function (Func));
   --  Copy the extension attributes from a declaration to a call

   function Argument_Registers return Register_Budget;
   --  Determine the register budget for arguments based on the ABI

   procedure Consume_Registers
     (Budget : in out Register_Budget; MD : MD_Type);
   --  Account for an ordinary parameter of the given type

   function Classify_Record
     (GT       : GL_Type;
      Budget   : in out Register_Budget;
      Is_Fixed : Boolean := True) return Record_Passing;
   --  Classify a native by-copy record and consume registers for a named
   --  parameter. LLVM allocates the registers for unnamed parameters.

   function Record_Result
     (E : Subprogram_Type_Or_Kind_Id) return Record_Passing;
   --  If E is a function to which the RISC-V ABI for return values of record
   --  type applies, compute how the record is supposed to be returned.

   function Pack_Record
     (V : GL_Value; Passing : Record_Passing; N : Node_Id)
      return GL_Value_Array;
   --  Make the LLVM arguments, including a private copy for Indirect

   function Unpack_Record
     (GT      : GL_Type;
      Passing : Record_Passing;
      Values  : GL_Value_Array;
      Name    : String := "") return GL_Value;
   --  Reconstruct an Ada value from its LLVM arguments

   function Coerced_Return_Type (Passing : Record_Passing) return MD_Type;
   --  The MD_Type to which the record should be coerced to return it from a
   --  function.

   function Pack_Return
     (V : GL_Value; Passing : Record_Passing; N : Node_Id) return GL_Value;
   --  Pack the record value V for returning from a function

   function Unpack_Return
     (GT : GL_Type; V : GL_Value; Passing : Record_Passing) return GL_Value;
   --  Unpack the return value V returned from a function

end GNATLLVM.RISCV_ABI;

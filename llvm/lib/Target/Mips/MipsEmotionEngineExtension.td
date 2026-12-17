def FeatureEmotionEngineExtension : SubtargetFeature<"emotion_engine", "HasEmotionEngineExtension", "true",
  "Enable the new emotion engine extension">;

def HasEmotionEngineExtension : Predicate<"Subtarget->HasEmotionEngineExtension()">,
                       AssemblerPredicate<(all_of FeatureEmotionEngineExtension), "emotion_engine">;

// EE GPRs are 128 bits wide. This class gives the existing GPRs a 128-bit
// type for instructions which access the whole register.
def GPR128EE : RegisterClass<"Mips", [i128], 128, (add GPR64)>;

def GPR128EEOpnd : RegisterOperand<GPR128EE> {
  let ParserMatchClass = GPR64AsmOperand;
  // GPR128EE holds the same registers as GPR64.
  let DecoderMethod = "DecodeGPR64RegisterClass";
}

class ASE_EE {
  list<Predicate> ASEPredicate = [HasEmotionEngineExtension];
}

// 128-bit MMI instructions: funct selects the MMI0-MMI3 group and bits 10..6
// select the operation within it.
class MMI_FM<bits<6> funct, bits<5> subop> : StdArch {
  bits<5> rs;
  bits<5> rt;
  bits<5> rd;

  bits<32> Inst;

  let Inst{31-26} = 0x1c;
  let Inst{25-21} = rs;
  let Inst{20-16} = rt;
  let Inst{15-11} = rd;
  let Inst{10-6}  = subop;
  let Inst{5-0}   = funct;
}

class MMI_RT_FM<bits<6> funct, bits<5> subop> : MMI_FM<funct, subop> {
  let Inst{25-21} = 0;
}

class MMI_RS_RT_FM<bits<6> funct, bits<5> subop> : MMI_FM<funct, subop> {
  let Inst{15-11} = 0;
}

class MMI_RD_FM<bits<6> funct, bits<5> subop> : MMI_FM<funct, subop> {
  let Inst{25-16} = 0;
}

class MMI_RS_FM<bits<6> funct, bits<5> subop> : MMI_FM<funct, subop> {
  let Inst{20-11} = 0;
}

// Parallel shifts by an immediate: bits 10..6 hold the shift amount.
class MMI_SA_FM<bits<6> funct> : StdArch {
  bits<5> rt;
  bits<5> rd;
  bits<5> shamt;

  bits<32> Inst;

  let Inst{31-26} = 0x1c;
  let Inst{25-21} = 0;
  let Inst{20-16} = rt;
  let Inst{15-11} = rd;
  let Inst{10-6}  = shamt;
  let Inst{5-0}   = funct;
}

class MMI_R2<string opstr> :
  InstSE<(outs GPR128EEOpnd:$rd), (ins GPR128EEOpnd:$rt),
         !strconcat(opstr, "\t$rd, $rt"), [], NoItinerary, FrmR, opstr> {
  let hasSideEffects = 0;
}

class MMI_R3<string opstr> :
  InstSE<(outs GPR128EEOpnd:$rd), (ins GPR128EEOpnd:$rs, GPR128EEOpnd:$rt),
         !strconcat(opstr, "\t$rd, $rs, $rt"), [], NoItinerary, FrmR, opstr> {
  let hasSideEffects = 0;
}

// Only the lower 64 bits of the sources are read.
class MMI_R3_LO<string opstr> :
  InstSE<(outs GPR128EEOpnd:$rd), (ins GPR64Opnd:$rs, GPR64Opnd:$rt),
         !strconcat(opstr, "\t$rd, $rs, $rt"), [], NoItinerary, FrmR, opstr> {
  let hasSideEffects = 0;
}

class MMI_SHIFT<string opstr> :
  InstSE<(outs GPR128EEOpnd:$rd), (ins GPR128EEOpnd:$rt, uimm5:$shamt),
         !strconcat(opstr, "\t$rd, $rt, $shamt"), [], NoItinerary, FrmR,
         opstr> {
  let hasSideEffects = 0;
}

class MMI_SHIFTV<string opstr> :
  InstSE<(outs GPR128EEOpnd:$rd), (ins GPR128EEOpnd:$rt, GPR128EEOpnd:$rs),
         !strconcat(opstr, "\t$rd, $rt, $rs"), [], NoItinerary, FrmR,
         opstr> {
  let hasSideEffects = 0;
}

// PMFHL.* rearrange the whole 128-bit HI and LO into rd.
class MMI_PMFHL<string opstr> :
  InstSE<(outs GPR128EEOpnd:$rd), (ins), !strconcat(opstr, "\t$rd"), [],
         II_MFHI_MFLO, FrmR, opstr> {
  let Uses = [HI0, LO0, HI1_EE, LO1_EE];
  let hasSideEffects = 0;
}

let AdditionalPredicates = [NotInMicroMips] in {
  def DIV1 : Div<"div1", II_DIV, GPR32Opnd, [HI1_EE, LO1_EE]>, MULT_FM<0x1c, 0x1a>,
             ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def DIVU1 : Div<"divu1", II_DIVU, GPR32Opnd, [HI1_EE, LO1_EE]>, MULT_FM<0x1c, 0x1b>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;

  def MFHI1 : MoveFromLOHI<"mfhi1", GPR64Opnd, HI1_EE>, MFLO_FM<0x10>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE {
    let Inst{31-26} = 0x1c;
  }
  def MFLO1 : MoveFromLOHI<"mflo1", GPR64Opnd, LO1_EE>, MFLO_FM<0x12>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE {
    let Inst{31-26} = 0x1c;
  }
  def MFSA : MoveFromLOHI<"mfsa", GPR64Opnd, SA_EE>, MFLO_FM<0x28>,
             ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def MTHI1 : MoveToLOHI<"mthi1", GPR64Opnd, [HI1_EE]>, MTLO_FM<0x11>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE {
    let Inst{31-26} = 0x1c;
  }
  // The EE manual lists funct 0x11 (MTHI1) here, which is a typo.
  def MTLO1 : MoveToLOHI<"mtlo1", GPR64Opnd, [LO1_EE]>, MTLO_FM<0x13>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE {
    let Inst{31-26} = 0x1c;
  }
  def MTSA : MoveToLOHI<"mtsa", GPR64Opnd, [SA_EE]>, MTLO_FM<0x29>,
             ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  let Defs = [SA_EE], hasSideEffects = 0 in {
  def MTSAB : InstSE<(outs), (ins GPR64Opnd:$rs, uimm16:$imm16),
                     "mtsab\t$rs, $imm16", [], II_MTHI_MTLO, FrmOther, "mtsab">,
              TEQI_FM<0x18>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def MTSAH : InstSE<(outs), (ins GPR64Opnd:$rs, uimm16:$imm16),
                     "mtsah\t$rs, $imm16", [], II_MTHI_MTLO, FrmOther, "mtsah">,
              TEQI_FM<0x19>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  }

  let Defs = [HI1_EE, LO1_EE], hasSideEffects = 0 in {
  def MULT1 : InstSE<(outs GPR32Opnd:$rd), (ins GPR32Opnd:$rs, GPR32Opnd:$rt),
                     "mult1\t$rd, $rs, $rt", [], II_MULT, FrmR, "mult1">,
              ADD_FM<0x1c, 0x18>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def MULTU1 : InstSE<(outs GPR32Opnd:$rd), (ins GPR32Opnd:$rs, GPR32Opnd:$rt),
                      "multu1\t$rd, $rs, $rt", [], II_MULTU, FrmR, "multu1">,
               ADD_FM<0x1c, 0x19>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  }

  def PABSH : MMI_R2<"pabsh">, MMI_RT_FM<0x28, 0x05>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PABSW : MMI_R2<"pabsw">, MMI_RT_FM<0x28, 0x01>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PADDB : MMI_R3<"paddb">, MMI_FM<0x08, 0x08>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PADDH : MMI_R3<"paddh">, MMI_FM<0x08, 0x04>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PADDSB : MMI_R3<"paddsb">, MMI_FM<0x08, 0x18>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PADDSH : MMI_R3<"paddsh">, MMI_FM<0x08, 0x14>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PADDSW : MMI_R3<"paddsw">, MMI_FM<0x08, 0x10>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PADDUB : MMI_R3<"paddub">, MMI_FM<0x28, 0x18>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PADDUH : MMI_R3<"padduh">, MMI_FM<0x28, 0x14>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PADDUW : MMI_R3<"padduw">, MMI_FM<0x28, 0x10>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PADDW : MMI_R3<"paddw">, MMI_FM<0x08, 0x00>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PADSBH : MMI_R3<"padsbh">, MMI_FM<0x28, 0x04>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PAND : MMI_R3<"pand">, MMI_FM<0x09, 0x12>,
             ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PCEQB : MMI_R3<"pceqb">, MMI_FM<0x28, 0x0a>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PCEQH : MMI_R3<"pceqh">, MMI_FM<0x28, 0x06>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PCEQW : MMI_R3<"pceqw">, MMI_FM<0x28, 0x02>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PCGTB : MMI_R3<"pcgtb">, MMI_FM<0x08, 0x0a>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PCGTH : MMI_R3<"pcgth">, MMI_FM<0x08, 0x06>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PCGTW : MMI_R3<"pcgtw">, MMI_FM<0x08, 0x02>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PCPYH : MMI_R2<"pcpyh">, MMI_RT_FM<0x29, 0x1b>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PCPYLD : MMI_R3_LO<"pcpyld">, MMI_FM<0x09, 0x0e>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PCPYUD : MMI_R3<"pcpyud">, MMI_FM<0x29, 0x0e>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  // Writes the whole 128-bit HI and LO. The divisor is the lower halfword of rt.
  let Defs = [HI0, LO0, HI1_EE, LO1_EE], hasSideEffects = 0 in
  def PDIVBW : InstSE<(outs), (ins GPR128EEOpnd:$rs, GPR32Opnd:$rt),
                      "pdivbw\t$rs, $rt", [], II_DIV, FrmR, "pdivbw">,
               MMI_RS_RT_FM<0x09, 0x1d>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  let Defs = [HI0, LO0, HI1_EE, LO1_EE], hasSideEffects = 0 in
  def PDIVUW : InstSE<(outs), (ins GPR128EEOpnd:$rs, GPR128EEOpnd:$rt),
                      "pdivuw\t$rs, $rt", [], II_DIVU, FrmR, "pdivuw">,
               MMI_RS_RT_FM<0x29, 0x0d>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  let Defs = [HI0, LO0, HI1_EE, LO1_EE], hasSideEffects = 0 in
  def PDIVW : InstSE<(outs), (ins GPR128EEOpnd:$rs, GPR128EEOpnd:$rt),
                     "pdivw\t$rs, $rt", [], II_DIV, FrmR, "pdivw">,
              MMI_RS_RT_FM<0x09, 0x0d>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PEXCH : MMI_R2<"pexch">, MMI_RT_FM<0x29, 0x1a>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PEXCW : MMI_R2<"pexcw">, MMI_RT_FM<0x29, 0x1e>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PEXEH : MMI_R2<"pexeh">, MMI_RT_FM<0x09, 0x1a>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PEXEW : MMI_R2<"pexew">, MMI_RT_FM<0x09, 0x1e>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PEXT5 : MMI_R2<"pext5">, MMI_RT_FM<0x08, 0x1e>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PEXTLB : MMI_R3_LO<"pextlb">, MMI_FM<0x08, 0x1a>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PEXTLH : MMI_R3_LO<"pextlh">, MMI_FM<0x08, 0x16>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PEXTLW : MMI_R3_LO<"pextlw">, MMI_FM<0x08, 0x12>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PEXTUB : MMI_R3<"pextub">, MMI_FM<0x28, 0x1a>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PEXTUH : MMI_R3<"pextuh">, MMI_FM<0x28, 0x16>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PEXTUW : MMI_R3<"pextuw">, MMI_FM<0x28, 0x12>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  // Writes the whole 128-bit HI and LO, the upper words are undefined.
  let Defs = [HI0, LO0, HI1_EE, LO1_EE] in {
  def PHMADH : MMI_R3<"phmadh">, MMI_FM<0x09, 0x11>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PHMSBH : MMI_R3<"phmsbh">, MMI_FM<0x09, 0x15>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  }
  def PINTEH : MMI_R3<"pinteh">, MMI_FM<0x29, 0x0a>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  // Reads the upper 64 bits of rs and the lower 64 bits of rt.
  def PINTH : InstSE<(outs GPR128EEOpnd:$rd),
                     (ins GPR128EEOpnd:$rs, GPR64Opnd:$rt),
                     "pinth\t$rd, $rs, $rt", [], NoItinerary, FrmR, "pinth">,
              MMI_FM<0x09, 0x0a>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE {
    let hasSideEffects = 0;
  }
  let Defs = [HI0, LO0, HI1_EE, LO1_EE], Uses = [HI0, LO0, HI1_EE, LO1_EE] in {
  def PMADDH : MMI_R3<"pmaddh">, MMI_FM<0x09, 0x10>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PMADDUW : MMI_R3<"pmadduw">, MMI_FM<0x29, 0x00>,
                ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PMADDW : MMI_R3<"pmaddw">, MMI_FM<0x09, 0x00>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  }
  def PMAXH : MMI_R3<"pmaxh">, MMI_FM<0x08, 0x07>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PMAXW : MMI_R3<"pmaxw">, MMI_FM<0x08, 0x03>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  let Uses = [HI0, HI1_EE], hasSideEffects = 0 in
  def PMFHI : InstSE<(outs GPR128EEOpnd:$rd), (ins), "pmfhi\t$rd", [],
                     II_MFHI_MFLO, FrmR, "pmfhi">,
              MMI_RD_FM<0x09, 0x08>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PMFHL_LH : MMI_PMFHL<"pmfhl.lh">, MMI_RD_FM<0x30, 0x03>,
                 ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PMFHL_LW : MMI_PMFHL<"pmfhl.lw">, MMI_RD_FM<0x30, 0x00>,
                 ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PMFHL_SH : MMI_PMFHL<"pmfhl.sh">, MMI_RD_FM<0x30, 0x04>,
                 ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PMFHL_SLW : MMI_PMFHL<"pmfhl.slw">, MMI_RD_FM<0x30, 0x02>,
                  ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PMFHL_UW : MMI_PMFHL<"pmfhl.uw">, MMI_RD_FM<0x30, 0x01>,
                 ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  let Uses = [LO0, LO1_EE], hasSideEffects = 0 in
  def PMFLO : InstSE<(outs GPR128EEOpnd:$rd), (ins), "pmflo\t$rd", [],
                     II_MFHI_MFLO, FrmR, "pmflo">,
              MMI_RD_FM<0x09, 0x09>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PMINH : MMI_R3<"pminh">, MMI_FM<0x28, 0x07>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PMINW : MMI_R3<"pminw">, MMI_FM<0x28, 0x03>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  let Defs = [HI0, LO0, HI1_EE, LO1_EE], Uses = [HI0, LO0, HI1_EE, LO1_EE] in {
  def PMSUBH : MMI_R3<"pmsubh">, MMI_FM<0x09, 0x14>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PMSUBW : MMI_R3<"pmsubw">, MMI_FM<0x09, 0x04>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  }
  let Defs = [HI0, HI1_EE], hasSideEffects = 0 in
  def PMTHI : InstSE<(outs), (ins GPR128EEOpnd:$rs), "pmthi\t$rs", [],
                     II_MTHI_MTLO, FrmR, "pmthi">,
              MMI_RS_FM<0x29, 0x08>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  // Writes words 0 and 2 of HI and LO, words 1 and 3 are not changed.
  let Defs = [HI0, LO0, HI1_EE, LO1_EE], hasSideEffects = 0 in
  def PMTHL_LW : InstSE<(outs), (ins GPR128EEOpnd:$rs), "pmthl.lw\t$rs", [],
                        II_MTHI_MTLO, FrmR, "pmthl.lw">,
                 MMI_RS_FM<0x31, 0x00>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  let Defs = [LO0, LO1_EE], hasSideEffects = 0 in
  def PMTLO : InstSE<(outs), (ins GPR128EEOpnd:$rs), "pmtlo\t$rs", [],
                     II_MTHI_MTLO, FrmR, "pmtlo">,
              MMI_RS_FM<0x29, 0x09>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  let Defs = [HI0, LO0, HI1_EE, LO1_EE] in {
  def PMULTH : MMI_R3<"pmulth">, MMI_FM<0x09, 0x1c>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PMULTUW : MMI_R3<"pmultuw">, MMI_FM<0x29, 0x0c>,
                ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PMULTW : MMI_R3<"pmultw">, MMI_FM<0x09, 0x0c>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  }
  def PNOR : MMI_R3<"pnor">, MMI_FM<0x29, 0x13>,
             ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def POR : MMI_R3<"por">, MMI_FM<0x29, 0x12>,
            ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PPAC5 : MMI_R2<"ppac5">, MMI_RT_FM<0x08, 0x1f>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PPACB : MMI_R3<"ppacb">, MMI_FM<0x08, 0x1b>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PPACH : MMI_R3<"ppach">, MMI_FM<0x08, 0x17>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PPACW : MMI_R3<"ppacw">, MMI_FM<0x08, 0x13>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PREVH : MMI_R2<"prevh">, MMI_RT_FM<0x09, 0x1b>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PROT3W : MMI_R2<"prot3w">, MMI_RT_FM<0x09, 0x1f>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  // Only the lower 4 bits of the shift amount are used.
  def PSLLH : MMI_SHIFT<"psllh">, MMI_SA_FM<0x34>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  // Only the lower 32 bits of each doubleword are shifted, the results are
  // sign-extended to 64 bits.
  def PSLLVW : MMI_SHIFTV<"psllvw">, MMI_FM<0x09, 0x02>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PSLLW : MMI_SHIFT<"psllw">, MMI_SA_FM<0x3c>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  // Only the lower 4 bits of the shift amount are used.
  def PSRAH : MMI_SHIFT<"psrah">, MMI_SA_FM<0x37>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  // Only the lower 32 bits of each doubleword are shifted, the results are
  // sign-extended to 64 bits.
  def PSRAVW : MMI_SHIFTV<"psravw">, MMI_FM<0x29, 0x03>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PSRAW : MMI_SHIFT<"psraw">, MMI_SA_FM<0x3f>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  // Only the lower 4 bits of the shift amount are used.
  def PSRLH : MMI_SHIFT<"psrlh">, MMI_SA_FM<0x36>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  // Only the lower 32 bits of each doubleword are shifted, the results are
  // sign-extended to 64 bits.
  def PSRLVW : MMI_SHIFTV<"psrlvw">, MMI_FM<0x09, 0x03>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PSRLW : MMI_SHIFT<"psrlw">, MMI_SA_FM<0x3e>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PSUBB : MMI_R3<"psubb">, MMI_FM<0x08, 0x09>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PSUBH : MMI_R3<"psubh">, MMI_FM<0x08, 0x05>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PSUBSB : MMI_R3<"psubsb">, MMI_FM<0x08, 0x19>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PSUBSH : MMI_R3<"psubsh">, MMI_FM<0x08, 0x15>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PSUBSW : MMI_R3<"psubsw">, MMI_FM<0x08, 0x11>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PSUBUB : MMI_R3<"psubub">, MMI_FM<0x28, 0x19>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PSUBUH : MMI_R3<"psubuh">, MMI_FM<0x28, 0x15>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PSUBUW : MMI_R3<"psubuw">, MMI_FM<0x28, 0x11>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PSUBW : MMI_R3<"psubw">, MMI_FM<0x08, 0x01>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def PXOR : MMI_R3<"pxor">, MMI_FM<0x09, 0x13>,
             ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  let Uses = [SA_EE] in
  def QFSRV : MMI_R3<"qfsrv">, MMI_FM<0x28, 0x1b>,
              ISA_MIPS3_NOT_32R6_64R6, ASE_EE;

  // Instructions which reuse encodings of other ISAs (LQ: MSA major opcode,
  // SQ: SPECIAL3, MADD1: CLZ, MADDU1: CLO, PLZCW: MSUB) are decoded from a
  // separate table.
  let DecoderNamespace = "EmotionEngine" in {
  def LQ : LoadMemory<"lq", GPR128EEOpnd, mem_simmptr, null_frag, II_LD>,
           LW_FM<0x1e>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def SQ : StoreMemory<"sq", GPR128EEOpnd, mem_simmptr, null_frag, II_SD>,
           LW_FM<0x1f>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE;

  let Defs = [HI1_EE, LO1_EE], Uses = [HI1_EE, LO1_EE] in {
  def MADD1 : InstSE<(outs GPR32Opnd:$rd), (ins GPR32Opnd:$rs, GPR32Opnd:$rt),
                     "madd1\t$rd, $rs, $rt", [], II_MADD, FrmR, "madd1">,
              ADD_FM<0x1c, 0x20>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  def MADDU1 : InstSE<(outs GPR32Opnd:$rd), (ins GPR32Opnd:$rs, GPR32Opnd:$rt),
                      "maddu1\t$rd, $rs, $rt", [], II_MADDU, FrmR, "maddu1">,
               ADD_FM<0x1c, 0x21>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE;
  }

  def PLZCW : InstSE<(outs GPR64Opnd:$rd), (ins GPR64Opnd:$rs),
                     "plzcw\t$rd, $rs", [], NoItinerary, FrmR, "plzcw">,
              MMI_FM<0x04, 0x00>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE {
    let Inst{20-16} = 0;
    let hasSideEffects = 0;
  }
  }
}


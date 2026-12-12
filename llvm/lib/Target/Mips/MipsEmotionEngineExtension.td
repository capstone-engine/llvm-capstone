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
  let Defs = [HI0, LO0, HI1_EE, LO1_EE], Uses = [HI0, LO0, HI1_EE, LO1_EE] in
  def PMADDH : MMI_R3<"pmaddh">, MMI_FM<0x09, 0x10>,
               ISA_MIPS3_NOT_32R6_64R6, ASE_EE;

  // Instructions which reuse encodings of other ISAs (LQ: MSA major opcode,
  // MADD1: CLZ, MADDU1: CLO, PLZCW: MSUB) are decoded from a separate table.
  let DecoderNamespace = "EmotionEngine" in {
  def LQ : LoadMemory<"lq", GPR128EEOpnd, mem_simmptr, null_frag, II_LD>,
           LW_FM<0x1e>, ISA_MIPS3_NOT_32R6_64R6, ASE_EE;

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


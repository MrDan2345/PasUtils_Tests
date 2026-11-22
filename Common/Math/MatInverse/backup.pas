unit Backup;

{$include PasUtilsMode.inc}

interface

uses
  Classes,
  SysUtils,
  CommonUtils;

function UMatInverse_SSE1(const m: TUMat): TUMat; assembler;
function UMatInverse_Pas(const m: TUMat): TUMat;

implementation

//working but unoptimized
{$push}{$warnings off}
function UMatInverse_SSE1(const m: TUMat): TUMat;
const One: Single = 1;
var
  Vec0, Vec1, Vec2, Vec3: TUVec4;
  Inv0, Inv1, Inv2, Inv3: TUVec4;
  Row0: TUVec4;
  Coef00, Coef02, Coef03: Single;
  Coef04, Coef06, Coef07: Single;
  Coef08, Coef10, Coef11: Single;
  Coef12, Coef14, Coef15: Single;
  Coef16, Coef18, Coef19: Single;
  Coef20, Coef22, Coef23: Single;
  Dot0: Single;
  InvDet: Single;
asm
  mov rax, m  // rax = source matrix
  mov rdx, Result  // rdx = result matrix

  // ============================================================================
  // Calculate all Coef values
  // ============================================================================

  // Coef00 = m[2,2] * m[3,3] - m[3,2] * m[2,3]
  movss xmm0, [rax+40]    // m[2,2]
  movss xmm1, [rax+60]    // m[3,3]
  mulss xmm0, xmm1
  movss xmm1, [rax+56]    // m[3,2]
  movss xmm2, [rax+44]    // m[2,3]
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss dword ptr [Coef00], xmm0       // Coef00

  // Coef02 = m[1,2] * m[3,3] - m[3,2] * m[1,3]
  movss xmm0, [rax+24]    // m[1,2]
  movss xmm1, [rax+60]    // m[3,3]
  mulss xmm0, xmm1
  movss xmm1, [rax+56]    // m[3,2]
  movss xmm2, [rax+28]    // m[1,3]
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss [Coef02], xmm0     // Coef02

  // Coef03 = m[1,2] * m[2,3] - m[2,2] * m[1,3]
  movss xmm0, [rax+24]    // m[1,2]
  movss xmm1, [rax+44]    // m[2,3]
  mulss xmm0, xmm1
  movss xmm1, [rax+40]    // m[2,2]
  movss xmm2, [rax+28]    // m[1,3]
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss [Coef03], xmm0     // Coef03

  // Coef04 = m[2,1] * m[3,3] - m[3,1] * m[2,3]
  movss xmm0, [rax+36]    // m[2,1]
  movss xmm1, [rax+60]    // m[3,3]
  mulss xmm0, xmm1
  movss xmm1, [rax+52]    // m[3,1]
  movss xmm2, [rax+44]    // m[2,3]
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss [Coef04], xmm0    // Coef04

  // Coef06 = m[1,1] * m[3,3] - m[3,1] * m[1,3]
  movss xmm0, [rax+20]    // m[1,1]
  movss xmm1, [rax+60]    // m[3,3]
  mulss xmm0, xmm1
  movss xmm1, [rax+52]    // m[3,1]
  movss xmm2, [rax+28]    // m[1,3]
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss [Coef06], xmm0    // Coef06

  // Coef07 = m[1,1] * m[2,3] - m[2,1] * m[1,3]
  movss xmm0, [rax+20]    // m[1,1]
  movss xmm1, [rax+44]    // m[2,3]
  mulss xmm0, xmm1
  movss xmm1, [rax+36]    // m[2,1]
  movss xmm2, [rax+28]    // m[1,3]
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss [Coef07], xmm0    // Coef07

  // Coef08 = m[2,1] * m[3,2] - m[3,1] * m[2,2]
  movss xmm0, [rax+36]    // m[2,1]
  movss xmm1, [rax+56]    // m[3,2]
  mulss xmm0, xmm1
  movss xmm1, [rax+52]    // m[3,1]
  movss xmm2, [rax+40]    // m[2,2]
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss [Coef08], xmm0    // Coef08

  // Coef10 = m[1,1] * m[3,2] - m[3,1] * m[1,2]
  movss xmm0, [rax+20]    // m[1,1]
  movss xmm1, [rax+56]    // m[3,2]
  mulss xmm0, xmm1
  movss xmm1, [rax+52]    // m[3,1]
  movss xmm2, [rax+24]    // m[1,2]
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss [Coef10], xmm0    // Coef10

  // Coef11 = m[1,1] * m[2,2] - m[2,1] * m[1,2]
  movss xmm0, [rax+20]    // m[1,1]
  movss xmm1, [rax+40]    // m[2,2]
  mulss xmm0, xmm1
  movss xmm1, [rax+36]    // m[2,1]
  movss xmm2, [rax+24]    // m[1,2]
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss [Coef11], xmm0    // Coef11

  // Coef12 = m[2,0] * m[3,3] - m[3,0] * m[2,3]
  movss xmm0, [rax+32]    // m[2,0]
  movss xmm1, [rax+60]    // m[3,3]
  mulss xmm0, xmm1
  movss xmm1, [rax+48]    // m[3,0]
  movss xmm2, [rax+44]    // m[2,3]
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss [Coef12], xmm0    // Coef12

  // Coef14 = m[1,0] * m[3,3] - m[3,0] * m[1,3]
  movss xmm0, [rax+16]    // m[1,0]
  movss xmm1, [rax+60]    // m[3,3]
  mulss xmm0, xmm1
  movss xmm1, [rax+48]    // m[3,0]
  movss xmm2, [rax+28]    // m[1,3]
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss [Coef14], xmm0    // Coef14

  // Coef15 = m[1,0] * m[2,3] - m[2,0] * m[1,3]
  movss xmm0, [rax+16]    // m[1,0]
  movss xmm1, [rax+44]    // m[2,3]
  mulss xmm0, xmm1
  movss xmm1, [rax+32]    // m[2,0]
  movss xmm2, [rax+28]    // m[1,3]
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss [Coef15], xmm0    // Coef15

  // Coef16 = m[2,0] * m[3,2] - m[3,0] * m[2,2]
  movss xmm0, [rax+32]    // m[2,0]
  movss xmm1, [rax+56]    // m[3,2]
  mulss xmm0, xmm1
  movss xmm1, [rax+48]    // m[3,0]
  movss xmm2, [rax+40]    // m[2,2]
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss [Coef16], xmm0    // Coef16

  // Coef18 = m[1,0] * m[3,2] - m[3,0] * m[1,2]
  movss xmm0, [rax+16]    // m[1,0]
  movss xmm1, [rax+56]    // m[3,2]
  mulss xmm0, xmm1
  movss xmm1, [rax+48]    // m[3,0]
  movss xmm2, [rax+24]    // m[1,2]
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss [Coef18], xmm0    // Coef18

  // Coef19 = m[1,0] * m[2,2] - m[2,0] * m[1,2]
  movss xmm0, [rax+16]    // m[1,0]
  movss xmm1, [rax+40]    // m[2,2]
  mulss xmm0, xmm1
  movss xmm1, [rax+32]    // m[2,0]
  movss xmm2, [rax+24]    // m[1,2]
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss [Coef19], xmm0    // Coef19

  // Coef20 = m[2,0] * m[3,1] - m[3,0] * m[2,1]
  movss xmm0, [rax+32]    // m[2,0]
  movss xmm1, [rax+52]    // m[3,1]
  mulss xmm0, xmm1
  movss xmm1, [rax+48]    // m[3,0]
  movss xmm2, [rax+36]    // m[2,1]
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss [Coef20], xmm0    // Coef20

  // Coef22 = m[1,0] * m[3,1] - m[3,0] * m[1,1]
  movss xmm0, [rax+16]    // m[1,0]
  movss xmm1, [rax+52]    // m[3,1]
  mulss xmm0, xmm1
  movss xmm1, [rax+48]    // m[3,0]
  movss xmm2, [rax+20]    // m[1,1]
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss [Coef22], xmm0    // Coef22

  // Coef23 = m[1,0] * m[2,1] - m[2,0] * m[1,1]
  movss xmm0, [rax+16]    // m[1,0]
  movss xmm1, [rax+36]    // m[2,1]
  mulss xmm0, xmm1
  movss xmm1, [rax+32]    // m[2,0]
  movss xmm2, [rax+20]    // m[1,1]
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss [Coef23], xmm0    // Coef23

  // ============================================================================
  // Build Vec0, Vec1, Vec2, Vec3 using SIMD
  // ============================================================================

  // Vec0 = [m[1,0], m[0,0], m[0,0], m[0,0]]
  movss xmm0, [rax+16]    // m[1,0]
  movss xmm1, [rax]       // m[0,0]
  movss xmm2, xmm1
  movss xmm3, xmm1
  unpcklps xmm0, xmm1     // [m[1,0], m[0,0], 0, 0]
  unpcklps xmm2, xmm3     // [m[0,0], m[0,0], 0, 0]
  movlhps xmm0, xmm2      // [m[1,0], m[0,0], m[0,0], m[0,0]]
  movups [Vec0], xmm0   // Vec0

  // Vec1 = [m[1,1], m[0,1], m[0,1], m[0,1]]
  movss xmm0, [rax+20]    // m[1,1]
  movss xmm1, [rax+4]     // m[0,1]
  movss xmm2, xmm1
  movss xmm3, xmm1
  unpcklps xmm0, xmm1
  unpcklps xmm2, xmm3
  movlhps xmm0, xmm2
  movups [Vec1], xmm0   // Vec1

  // Vec2 = [m[1,2], m[0,2], m[0,2], m[0,2]]
  movss xmm0, [rax+24]    // m[1,2]
  movss xmm1, [rax+8]     // m[0,2]
  movss xmm2, xmm1
  movss xmm3, xmm1
  unpcklps xmm0, xmm1
  unpcklps xmm2, xmm3
  movlhps xmm0, xmm2
  movups [Vec2], xmm0  // Vec2

  // Vec3 = [m[1,3], m[0,3], m[0,3], m[0,3]]
  movss xmm0, [rax+28]    // m[1,3]
  movss xmm1, [rax+12]    // m[0,3]
  movss xmm2, xmm1
  movss xmm3, xmm1
  unpcklps xmm0, xmm1
  unpcklps xmm2, xmm3
  movlhps xmm0, xmm2
  movups [Vec3], xmm0  // Vec3

  // ============================================================================
  // Calculate Inv0 using SIMD
  // Inv0[i] = sign[i] * (Vec1[i] * Coef_a - Vec2[i] * Coef_b + Vec3[i] * Coef_c)
  // ============================================================================

  // Inv0[0] = + (Vec1[0] * Coef00 - Vec2[0] * Coef04 + Vec3[0] * Coef08)
  movss xmm0, dword ptr [Vec1 + 0]    // Vec1[0]
  movss xmm1, [Coef00]       // Coef00
  mulss xmm0, xmm1
  movss xmm1, dword ptr [Vec2 + 0]   // Vec2[0]
  movss xmm2, [Coef04]    // Coef04
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss xmm1, dword ptr [Vec3 + 0]   // Vec3[0]
  movss xmm2, [Coef08]    // Coef08
  mulss xmm1, xmm2
  addss xmm0, xmm1
  movss dword ptr [Inv0 + 0], xmm0   // Inv0[0]

  // Inv0[1] = - (Vec1[1] * Coef00 - Vec2[1] * Coef04 + Vec3[1] * Coef08)
  movss xmm0, dword ptr [Vec1 + 1 * 4]   // Vec1[1]
  movss xmm1, [Coef00]       // Coef00
  mulss xmm0, xmm1
  movss xmm1, dword ptr [Vec2 + 1 * 4]   // Vec2[1]
  movss xmm2, [Coef04]    // Coef04
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss xmm1, dword ptr [Vec3 + 1 * 4]   // Vec3[1]
  movss xmm2, [Coef08]    // Coef08
  mulss xmm1, xmm2
  addss xmm0, xmm1
  xorps xmm1, xmm1
  subss xmm1, xmm0        // Negate
  movss dword ptr [Inv0 + 1 * 4], xmm1   // Inv0[1]

  // Inv0[2] = + (Vec1[2] * Coef02 - Vec2[2] * Coef06 + Vec3[2] * Coef10)
  movss xmm0, dword ptr [Vec1 + 2 * 4]   // Vec1[2]
  movss xmm1, [Coef02]     // Coef02
  mulss xmm0, xmm1
  movss xmm1, dword ptr [Vec2 + 2 * 4]   // Vec2[2]
  movss xmm2, [Coef06]    // Coef06
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss xmm1, dword ptr [Vec3 + 2 * 4]   // Vec3[2]
  movss xmm2, [Coef10]    // Coef10
  mulss xmm1, xmm2
  addss xmm0, xmm1
  movss dword ptr [Inv0 + 2 * 4], xmm0   // Inv0[2]

  // Inv0[3] = - (Vec1[3] * Coef03 - Vec2[3] * Coef07 + Vec3[3] * Coef11)
  movss xmm0, dword ptr [Vec1 + 3 * 4]   // Vec1[3]
  movss xmm1, [Coef03]     // Coef03
  mulss xmm0, xmm1
  movss xmm1, dword ptr [Vec2 + 3 * 4]   // Vec2[3]
  movss xmm2, [Coef07]    // Coef07
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss xmm1, dword ptr [Vec3 + 3 * 4]   // Vec3[3]
  movss xmm2, [Coef11]    // Coef11
  mulss xmm1, xmm2
  addss xmm0, xmm1
  xorps xmm1, xmm1
  subss xmm1, xmm0        // Negate
  movss dword ptr [Inv0 + 3 * 4], xmm1   // Inv0[3]

  // ============================================================================
  // Calculate Inv1
  // ============================================================================

  // Inv1[0] = - (Vec0[0] * Coef00 - Vec2[0] * Coef12 + Vec3[0] * Coef16)
  movss xmm0, dword ptr [Vec0 + 0]    // Vec0[0]
  movss xmm1, [Coef00]       // Coef00
  mulss xmm0, xmm1
  movss xmm1, dword ptr [Vec2 + 0]   // Vec2[0]
  movss xmm2, [Coef12]    // Coef12
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss xmm1, dword ptr [Vec3 + 0]   // Vec3[0]
  movss xmm2, [Coef16]    // Coef16
  mulss xmm1, xmm2
  addss xmm0, xmm1
  xorps xmm1, xmm1
  subss xmm1, xmm0        // Negate
  movss dword ptr [Inv1 + 0], xmm1   // Inv1[0]

  // Inv1[1] = + (Vec0[1] * Coef00 - Vec2[1] * Coef12 + Vec3[1] * Coef16)
  movss xmm0, dword ptr [Vec0 + 1 * 4]    // Vec0[1]
  movss xmm1, [Coef00]       // Coef00
  mulss xmm0, xmm1
  movss xmm1, dword ptr [Vec2 + 1 * 4]   // Vec2[1]
  movss xmm2, [Coef12]    // Coef12
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss xmm1, dword ptr [Vec3 + 1 * 4]   // Vec3[1]
  movss xmm2, [Coef16]    // Coef16
  mulss xmm1, xmm2
  addss xmm0, xmm1
  movss dword ptr [Inv1 + 1 * 4], xmm0   // Inv1[1]

  // Inv1[2] = - (Vec0[2] * Coef02 - Vec2[2] * Coef14 + Vec3[2] * Coef18)
  movss xmm0, dword ptr [Vec0 + 2 * 4]    // Vec0[2]
  movss xmm1, [Coef02]     // Coef02
  mulss xmm0, xmm1
  movss xmm1, dword ptr [Vec2 + 2 * 4]   // Vec2[2]
  movss xmm2, [Coef14]    // Coef14
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss xmm1, dword ptr [Vec3 + 2 * 4]   // Vec3[2]
  movss xmm2, [Coef18]    // Coef18
  mulss xmm1, xmm2
  addss xmm0, xmm1
  xorps xmm1, xmm1
  subss xmm1, xmm0        // Negate
  movss dword ptr [Inv1 + 2 * 4], xmm1   // Inv1[2]

  // Inv1[3] = + (Vec0[3] * Coef03 - Vec2[3] * Coef15 + Vec3[3] * Coef19)
  movss xmm0, dword ptr [Vec0 + 3 * 4]    // Vec0[3]
  movss xmm1, [Coef03]     // Coef03
  mulss xmm0, xmm1
  movss xmm1, dword ptr [Vec2 + 3 * 4]   // Vec2[3]
  movss xmm2, [Coef15]    // Coef15
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss xmm1, dword ptr [Vec3 + 3 * 4]   // Vec3[3]
  movss xmm2, [Coef19]    // Coef19
  mulss xmm1, xmm2
  addss xmm0, xmm1
  movss dword ptr [Inv1 + 3 * 4], xmm0   // Inv1[3]

  // ============================================================================
  // Calculate Inv2
  // ============================================================================

  // Inv2[0] = + (Vec0[0] * Coef04 - Vec1[0] * Coef12 + Vec3[0] * Coef20)
  movss xmm0, dword ptr [Vec0 + 0]    // Vec0[0]
  movss xmm1, [Coef04]    // Coef04
  mulss xmm0, xmm1
  movss xmm1, dword ptr [Vec1 + 0]    // Vec1[0]
  movss xmm2, [Coef12]    // Coef12
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss xmm1, dword ptr [Vec3 + 0]   // Vec3[0]
  movss xmm2, [Coef20]    // Coef20
  mulss xmm1, xmm2
  addss xmm0, xmm1
  movss dword ptr [Inv2 + 0], xmm0   // Inv2[0]

  // Inv2[1] = - (Vec0[1] * Coef04 - Vec1[1] * Coef12 + Vec3[1] * Coef20)
  movss xmm0, dword ptr [Vec0 + 1 * 4]    // Vec0[1]
  movss xmm1, [Coef04]    // Coef04
  mulss xmm0, xmm1
  movss xmm1, dword ptr [Vec1 + 1 * 4]   // Vec1[1]
  movss xmm2, [Coef12]    // Coef12
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss xmm1, dword ptr [Vec3 + 1 * 4]   // Vec3[1]
  movss xmm2, [Coef20]    // Coef20
  mulss xmm1, xmm2
  addss xmm0, xmm1
  xorps xmm1, xmm1
  subss xmm1, xmm0        // Negate
  movss dword ptr [Inv2 + 1 * 4], xmm1   // Inv2[1]

  // Inv2[2] = + (Vec0[2] * Coef06 - Vec1[2] * Coef14 + Vec3[2] * Coef22)
  movss xmm0, dword ptr [Vec0 + 2 * 4]    // Vec0[2]
  movss xmm1, [Coef06]    // Coef06
  mulss xmm0, xmm1
  movss xmm1, dword ptr [Vec1 + 2 * 4]   // Vec1[2]
  movss xmm2, [Coef14]    // Coef14
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss xmm1, dword ptr [Vec3 + 2 * 4]   // Vec3[2]
  movss xmm2, [Coef22]    // Coef22
  mulss xmm1, xmm2
  addss xmm0, xmm1
  movss dword ptr [Inv2 + 2 * 4], xmm0   // Inv2[2]

  // Inv2[3] = - (Vec0[3] * Coef07 - Vec1[3] * Coef15 + Vec3[3] * Coef23)
  movss xmm0, dword ptr [Vec0 + 3 * 4]    // Vec0[3]
  movss xmm1, [Coef07]    // Coef07
  mulss xmm0, xmm1
  movss xmm1, dword ptr [Vec1 + 3 * 4]   // Vec1[3]
  movss xmm2, [Coef15]    // Coef15
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss xmm1, dword ptr [Vec3 + 3 * 4]   // Vec3[3]
  movss xmm2, [Coef23]    // Coef23
  mulss xmm1, xmm2
  addss xmm0, xmm1
  xorps xmm1, xmm1
  subss xmm1, xmm0        // Negate
  movss dword ptr [Inv2 + 3 * 4], xmm1   // Inv2[3]

  // ============================================================================
  // Calculate Inv3
  // ============================================================================

  // Inv3[0] = - (Vec0[0] * Coef08 - Vec1[0] * Coef16 + Vec2[0] * Coef20)
  movss xmm0, dword ptr [Vec0 + 0]    // Vec0[0]
  movss xmm1, [Coef08]    // Coef08
  mulss xmm0, xmm1
  movss xmm1, dword ptr [Vec1 + 0]    // Vec1[0]
  movss xmm2, [Coef16]    // Coef16
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss xmm1, dword ptr [Vec2 + 0]   // Vec2[0]
  movss xmm2, [Coef20]    // Coef20
  mulss xmm1, xmm2
  addss xmm0, xmm1
  xorps xmm1, xmm1
  subss xmm1, xmm0        // Negate
  movss dword ptr [Inv3 + 0], xmm1   // Inv3[0]

  // Inv3[1] = + (Vec0[1] * Coef08 - Vec1[1] * Coef16 + Vec2[1] * Coef20)
  movss xmm0, dword ptr [Vec0 + 1 * 4]    // Vec0[1]
  movss xmm1, [Coef08]    // Coef08
  mulss xmm0, xmm1
  movss xmm1, dword ptr [Vec1 + 1 * 4]   // Vec1[1]
  movss xmm2, [Coef16]    // Coef16
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss xmm1, dword ptr [Vec2 + 1 * 4]   // Vec2[1]
  movss xmm2, [Coef20]    // Coef20
  mulss xmm1, xmm2
  addss xmm0, xmm1
  movss dword ptr [Inv3 + 1 * 4], xmm0   // Inv3[1]

  // Inv3[2] = - (Vec0[2] * Coef10 - Vec1[2] * Coef18 + Vec2[2] * Coef22)
  movss xmm0, dword ptr [Vec0 + 2 * 4]    // Vec0[2]
  movss xmm1, [Coef10]    // Coef10
  mulss xmm0, xmm1
  movss xmm1, dword ptr [Vec1 + 2 * 4]   // Vec1[2]
  movss xmm2, [Coef18]    // Coef18
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss xmm1, dword ptr [Vec2 + 2 * 4]   // Vec2[2]
  movss xmm2, [Coef22]    // Coef22
  mulss xmm1, xmm2
  addss xmm0, xmm1
  xorps xmm1, xmm1
  subss xmm1, xmm0        // Negate
  movss dword ptr [Inv3 + 2 * 4], xmm1   // Inv3[2]

  // Inv3[3] = + (Vec0[3] * Coef11 - Vec1[3] * Coef19 + Vec2[3] * Coef23)
  movss xmm0, dword ptr [Vec0 + 3 * 4]    // Vec0[3]
  movss xmm1, [Coef11]    // Coef11
  mulss xmm0, xmm1
  movss xmm1, dword ptr [Vec1 + 3 * 4]   // Vec1[3]
  movss xmm2, [Coef19]    // Coef19
  mulss xmm1, xmm2
  subss xmm0, xmm1
  movss xmm1, dword ptr [Vec2 + 3 * 4]   // Vec2[3]
  movss xmm2, [Coef23]    // Coef23
  mulss xmm1, xmm2
  addss xmm0, xmm1
  movss dword ptr [Inv3 + 3 * 4], xmm0   // Inv3[3]

  // ============================================================================
  // Build Row0 and calculate determinant
  // Row0 = [Inv0[0], Inv1[0], Inv2[0], Inv3[0]]
  // Dot0 = m[0,0]*Row0[0] + m[0,1]*Row0[1] + m[0,2]*Row0[2] + m[0,3]*Row0[3]
  // ============================================================================

  movss xmm0, dword ptr [Inv0 + 0]   // Inv0[0]
  movss xmm1, dword ptr [Inv1 + 0]   // Inv1[0]
  movss xmm2, dword ptr [Inv2 + 0]   // Inv2[0]
  movss xmm3, dword ptr [Inv3 + 0]   // Inv3[0]
  unpcklps xmm0, xmm1     // [Inv0[0], Inv1[0], 0, 0]
  unpcklps xmm2, xmm3     // [Inv2[0], Inv3[0], 0, 0]
  movlhps xmm0, xmm2      // Row0
  movups [Row0], xmm0

  // Calculate determinant using SIMD dot product
  movaps xmm1, [rax]      // Load m[0,*]
  mulps xmm0, xmm1        // Component-wise multiply

  // Horizontal add
  movaps xmm1, xmm0
  shufps xmm1, xmm1, $4E // Swap high and low
  addps xmm0, xmm1
  movaps xmm1, xmm0
  shufps xmm1, xmm1, $11
  addps xmm0, xmm1        // xmm0[0] = Dot0

  // Calculate 1/Dot0 and broadcast
  movss xmm1, [rip+One]
  divss xmm1, xmm0
  shufps xmm1, xmm1, 0    // Broadcast InvDet to all 4 components

  // ============================================================================
  // Multiply all Inv vectors by InvDet and store result
  // ============================================================================

  movups xmm0, [Inv0]  // Inv0
  mulps xmm0, xmm1
  movaps [rdi], xmm0      // Result row 0

  movups xmm0, [Inv1]  // Inv1
  mulps xmm0, xmm1
  movaps [rdi+16], xmm0   // Result row 1

  movups xmm0, [Inv2]  // Inv2
  mulps xmm0, xmm1
  movaps [rdi+32], xmm0   // Result row 2

  movups xmm0, [Inv3]  // Inv3
  mulps xmm0, xmm1
  movaps [rdi+48], xmm0   // Result row 3
end;
{$pop}

//reference Intel AP-928 implementation
function UMatInverse_Pas(const m: TUMat): TUMat;
var
  Coef00, Coef02, Coef03: Single;
  Coef04, Coef06, Coef07: Single;
  Coef08, Coef10, Coef11: Single;
  Coef12, Coef14, Coef15: Single;
  Coef16, Coef18, Coef19: Single;
  Coef20, Coef22, Coef23: Single;

  Vec0, Vec1, Vec2, Vec3: TUVec4;
  Inv0, Inv1, Inv2, Inv3: TUVec4;
  Row0: TUVec4;
  Dot0: Single;
  InvDet: Single;
begin
  Coef00 := m[2, 2] * m[3, 3] - m[3, 2] * m[2, 3];
  Coef02 := m[1, 2] * m[3, 3] - m[3, 2] * m[1, 3];
  Coef03 := m[1, 2] * m[2, 3] - m[2, 2] * m[1, 3];

  Coef04 := m[2, 1] * m[3, 3] - m[3, 1] * m[2, 3];
  Coef06 := m[1, 1] * m[3, 3] - m[3, 1] * m[1, 3];
  Coef07 := m[1, 1] * m[2, 3] - m[2, 1] * m[1, 3];

  Coef08 := m[2, 1] * m[3, 2] - m[3, 1] * m[2, 2];
  Coef10 := m[1, 1] * m[3, 2] - m[3, 1] * m[1, 2];
  Coef11 := m[1, 1] * m[2, 2] - m[2, 1] * m[1, 2];

  Coef12 := m[2, 0] * m[3, 3] - m[3, 0] * m[2, 3];
  Coef14 := m[1, 0] * m[3, 3] - m[3, 0] * m[1, 3];
  Coef15 := m[1, 0] * m[2, 3] - m[2, 0] * m[1, 3];

  Coef16 := m[2, 0] * m[3, 2] - m[3, 0] * m[2, 2];
  Coef18 := m[1, 0] * m[3, 2] - m[3, 0] * m[1, 2];
  Coef19 := m[1, 0] * m[2, 2] - m[2, 0] * m[1, 2];

  Coef20 := m[2, 0] * m[3, 1] - m[3, 0] * m[2, 1];
  Coef22 := m[1, 0] * m[3, 1] - m[3, 0] * m[1, 1];
  Coef23 := m[1, 0] * m[2, 1] - m[2, 0] * m[1, 1];

  Vec0[0] := m[1, 0];
  Vec0[1] := m[0, 0];
  Vec0[2] := m[0, 0];
  Vec0[3] := m[0, 0];

  Vec1[0] := m[1, 1];
  Vec1[1] := m[0, 1];
  Vec1[2] := m[0, 1];
  Vec1[3] := m[0, 1];

  Vec2[0] := m[1, 2];
  Vec2[1] := m[0, 2];
  Vec2[2] := m[0, 2];
  Vec2[3] := m[0, 2];

  Vec3[0] := m[1, 3];
  Vec3[1] := m[0, 3];
  Vec3[2] := m[0, 3];
  Vec3[3] := m[0, 3];

  Inv0[0] := + (Vec1[0] * Coef00 - Vec2[0] * Coef04 + Vec3[0] * Coef08);
  Inv0[1] := - (Vec1[1] * Coef00 - Vec2[1] * Coef04 + Vec3[1] * Coef08);
  Inv0[2] := + (Vec1[2] * Coef02 - Vec2[2] * Coef06 + Vec3[2] * Coef10);
  Inv0[3] := - (Vec1[3] * Coef03 - Vec2[3] * Coef07 + Vec3[3] * Coef11);

  Inv1[0] := - (Vec0[0] * Coef00 - Vec2[0] * Coef12 + Vec3[0] * Coef16);
  Inv1[1] := + (Vec0[1] * Coef00 - Vec2[1] * Coef12 + Vec3[1] * Coef16);
  Inv1[2] := - (Vec0[2] * Coef02 - Vec2[2] * Coef14 + Vec3[2] * Coef18);
  Inv1[3] := + (Vec0[3] * Coef03 - Vec2[3] * Coef15 + Vec3[3] * Coef19);

  Inv2[0] := + (Vec0[0] * Coef04 - Vec1[0] * Coef12 + Vec3[0] * Coef20);
  Inv2[1] := - (Vec0[1] * Coef04 - Vec1[1] * Coef12 + Vec3[1] * Coef20);
  Inv2[2] := + (Vec0[2] * Coef06 - Vec1[2] * Coef14 + Vec3[2] * Coef22);
  Inv2[3] := - (Vec0[3] * Coef07 - Vec1[3] * Coef15 + Vec3[3] * Coef23);

  Inv3[0] := - (Vec0[0] * Coef08 - Vec1[0] * Coef16 + Vec2[0] * Coef20);
  Inv3[1] := + (Vec0[1] * Coef08 - Vec1[1] * Coef16 + Vec2[1] * Coef20);
  Inv3[2] := - (Vec0[2] * Coef10 - Vec1[2] * Coef18 + Vec2[2] * Coef22);
  Inv3[3] := + (Vec0[3] * Coef11 - Vec1[3] * Coef19 + Vec2[3] * Coef23);

  Row0[0] := Inv0[0];
  Row0[1] := Inv1[0];
  Row0[2] := Inv2[0];
  Row0[3] := Inv3[0];

  Dot0 := m[0, 0] * Row0[0] + m[0, 1] * Row0[1] + m[0, 2] * Row0[2] + m[0, 3] * Row0[3];

  InvDet := 1.0 / Dot0;

  Result[0, 0] := Inv0[0] * InvDet;
  Result[0, 1] := Inv0[1] * InvDet;
  Result[0, 2] := Inv0[2] * InvDet;
  Result[0, 3] := Inv0[3] * InvDet;

  Result[1, 0] := Inv1[0] * InvDet;
  Result[1, 1] := Inv1[1] * InvDet;
  Result[1, 2] := Inv1[2] * InvDet;
  Result[1, 3] := Inv1[3] * InvDet;

  Result[2, 0] := Inv2[0] * InvDet;
  Result[2, 1] := Inv2[1] * InvDet;
  Result[2, 2] := Inv2[2] * InvDet;
  Result[2, 3] := Inv2[3] * InvDet;

  Result[3, 0] := Inv3[0] * InvDet;
  Result[3, 1] := Inv3[1] * InvDet;
  Result[3, 2] := Inv3[2] * InvDet;
  Result[3, 3] := Inv3[3] * InvDet;
end;

end.


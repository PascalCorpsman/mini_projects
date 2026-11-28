(******************************************************************************)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* This file is part of GFX Creator                                           *)
(*                                                                            *)
(*  See the file license.md, located under:                                   *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(******************************************************************************)

Const
  Epsilon = 0.00390625; // = 1 / 256 = 2^(-8), Unterscheiden sich 2 Float Werte um weniger als Epsilon, dann werden sie als Gleich angesehen

Type

  TBaseType = Double; // Alle Komponenten bestehen aus BaseType, zur Nutzung von OpenGL ist Single zwingend !!      

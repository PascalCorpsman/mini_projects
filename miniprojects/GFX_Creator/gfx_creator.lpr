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

Program gfx_creator;

{$MODE objfpc}{$H+}

Uses
{$IFDEF UNIX}
  cthreads,
{$ENDIF}
{$IFDEF HASAMIGA}
  athreads,
{$ENDIF}
  Interfaces, // this includes the LCL widgetset
  Forms, lnetvisual, Unit1, ugfxmodel, Unit2, uradialtreemenu, ugraphics,
  ucolordialog, uvectormath, uJSON, uncommenter, ufifo, umathsolver, utokenizer,
  ugenmathcalc, Unit3, umcp_server, umcp, urest;

{$R *.res}

Begin
  RequireDerivedFormResource := True;
  Application.Scaled:=True;
{$PUSH}{$WARN 5044 OFF}
  Application.MainFormOnTaskbar := True;
{$POP}
  Application.Initialize;
  Application.CreateForm(TForm1, Form1);
  Application.CreateForm(TForm2, Form2);
  Application.CreateForm(TForm3, Form3);
  Application.Run;
End.


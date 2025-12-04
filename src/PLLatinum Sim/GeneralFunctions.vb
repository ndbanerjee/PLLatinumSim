' PLLatinum Sim - PLL Simulation and Design Tool
' Copyright © 2025 Texas Instruments Incorporated - https://www.ti.com/
' SPDX-License-Identifier: MPL-2.0
' 
' This Source Code Form is subject to the terms of the Mozilla Public
' License, v. 2.0. If a copy of the MPL was not distributed with this
' file, You can obtain one at https://mozilla.org/MPL/2.0/.

Module GeneralFunctions

    Function ExtractValue(Buffer As String, SearchString As String) As String
        Dim Index As Integer
        Index = InStr(Buffer, SearchString)
        If Index < 1 Then
            ExtractValue = ""
        Else
            ExtractValue = Right(Buffer, Len(Buffer) - Index + 1 - Len(SearchString))
            If InStr(ExtractValue, ":") > 0 Then
                ExtractValue = Left(ExtractValue, InStr(ExtractValue, ":") - 1)
            End If
        End If
        If Right(ExtractValue, 1) = "'" Then
            ExtractValue = Left(ExtractValue, Len(ExtractValue) - 1)
        End If

        Return ExtractValue
    End Function

    Function Parser_ReplaceAllVariables(Rule As String, ByRef frm As TIPLLatinumForm) As String
        Dim Buffer As String, X As Double

        Rule = Parser_ReplaceVariable(Rule, "Fosc", frm.txtbox_Diagram_Fosc.Text)
        Rule = Parser_ReplaceVariable(Rule, "Fpd", frm.txtbox_Diagram_Fpd.Text)
        Rule = Parser_ReplaceVariable(Rule, "Fvco", frm.txtbox_Diagram_Fvco.Text)
        Rule = Parser_ReplaceVariable(Rule, "Fout", frm.txtbox_Diagram_Fout.Text)

        Rule = Parser_ReplaceVariable(Rule, "InputMult", frm.cmb_Diagram_InputMult.Text)

        Buffer = frm.txtbox_Diagram_LoopDiv.Text
        If (frm.txtbox_Diagram_LoopDiv_DivOrMultSign.Text = "x") And IsNumeric(Buffer) Then
            X = CDbl(Buffer)
            Buffer = CStr(1.0 / X)
        End If
        Rule = Parser_ReplaceVariable(Rule, "LoopDiv", Buffer)

        Buffer = frm.txtbox_Diagram_PLL_R.Text
        If (frm.txtbox_Diagram_PLL_R_DivOrMultSign.Text = "x") And IsNumeric(Buffer) Then
            X = CDbl(Buffer)
            Buffer = CStr(1.0 / X)
        End If
        Rule = Parser_ReplaceVariable(Rule, "PLL_R", Buffer)

        Rule = Parser_ReplaceVariable(Rule, "PLL_N", frm.txtbox_Diagram_PLL_N.Text)
        Rule = Parser_ReplaceVariable(Rule, "PLL_PreN", frm.cmb_Diagram_PreN.Text)

        Buffer = frm.txtbox_Diagram_VCODiv.Text
        If (frm.txtbox_diagram_VCODIV_DivOrMultSign.Text = "x") And IsNumeric(Buffer) Then
            X = CDbl(Buffer)
            Buffer = CStr(1.0 / X)
        End If
        Rule = Parser_ReplaceVariable(Rule, "VCODiv", Buffer)

        Rule = Parser_ReplaceVariable(Rule, "FracOrder", frm.cmb_Diagram_FractionalOrder.Text)
        Rule = Parser_ReplaceVariable(Rule, "FracRandomization", frm.txtbox_Diagram_Randomization.Text)
        Rule = Parser_ReplaceVariable(Rule, "Fnum", frm.txtbox_Diagram_Fnum.Text)
        Rule = Parser_ReplaceVariable(Rule, "Fden", frm.txtbox_Diagram_Fden.Text)

        Rule = Parser_ReplaceVariable(Rule, "Kpd", frm.cmb_Diagram_Kpd.Text)
        Rule = Parser_ReplaceVariable(Rule, "Kvco", frm.txtbox_Diagram_Kvco.Text)
        Rule = Parser_ReplaceVariable(Rule, "VCOCap", frm.txtbox_Diagram_VCOCap.Text)
        Rule = Parser_ReplaceVariable(Rule, "C1", frm.txtbox_Diagram_C1.Text)
        Rule = Parser_ReplaceVariable(Rule, "C2", frm.txtbox_Diagram_C2.Text)
        Rule = Parser_ReplaceVariable(Rule, "C3", frm.txtbox_Diagram_C3.Text)
        Rule = Parser_ReplaceVariable(Rule, "C4", frm.txtbox_Diagram_C4.Text)
        Rule = Parser_ReplaceVariable(Rule, "R1", frm.txtbox_Diagram_R1.Text)
        Rule = Parser_ReplaceVariable(Rule, "R2", frm.txtbox_Diagram_R2.Text)
        Rule = Parser_ReplaceVariable(Rule, "R3", frm.txtbox_Diagram_R3.Text)
        Rule = Parser_ReplaceVariable(Rule, "R4", frm.txtbox_Diagram_R4.Text)
        If frm.txtbox_Diagram_C4.Visible Then
            Rule = Parser_ReplaceVariable(Rule, "HighOrderCap", frm.txtbox_Diagram_C4.Text)
        ElseIf frm.txtbox_Diagram_C3.Visible Then
            Rule = Parser_ReplaceVariable(Rule, "HighOrderCap", frm.txtbox_Diagram_C3.Text)
        Else
            Rule = Parser_ReplaceVariable(Rule, "HighOrderCap", frm.txtbox_Diagram_C1.Text)
        End If
        Rule = Parser_ReplaceVariable(Rule, "MinHighOrderCap", frm.txtbox_FD_MinHighOrderCap.Text)

        Rule = Parser_ReplaceVariable(Rule, "LoopBandwidth", frm.txtbox_FD_BW.Text)
        Rule = Parser_ReplaceVariable(Rule, "PhaseMargin", frm.txtbox_FD_PM.Text)
        Rule = Parser_ReplaceVariable(Rule, "Gamma", frm.txtbox_FD_GA.Text)
        Rule = Parser_ReplaceVariable(Rule, "T31Ratio", frm.txtbox_FD_T31.Text)
        Rule = Parser_ReplaceVariable(Rule, "T43Ratio", frm.txtbox_FD_T43.Text)

        Rule = Parser_ReplaceVariable(Rule, "PLL_FOM", frm.txtbox_PN_PLL_FOM.Text)
        Rule = Parser_ReplaceVariable(Rule, "PLL_Flicker", frm.txtbox_PN_PLL_FLK.Text)

        Rule = Parser_ReplaceVariable(Rule, "LT_Initial", frm.txtbox_LT_VCOCAL_CoreStart.Text)
        Rule = Parser_ReplaceVariable(Rule, "LT_Slope", frm.txtbox_LT_VCOCAL_Slope.Text)
        Rule = Parser_ReplaceVariable(Rule, "LT_Final", frm.txtbox_LT_VCOCAL_FinalCal.Text)
        Rule = Parser_ReplaceVariable(Rule, "SMCLK", frm.txtbox_LT_VCOCAL_SMCLK.Text)
        Rule = Parser_ReplaceVariable(Rule, "SM2CLK", frm.txtbox_LT_VCOCAL_SMCLK2.Text)

        Rule = Parser_ReplaceVariable(Rule, "SpurOffset1", frm.txtbox_SP_Offset1.Text)
        Rule = Parser_ReplaceVariable(Rule, "SpurOffset2", frm.txtbox_SP_Offset2.Text)
        Rule = Parser_ReplaceVariable(Rule, "SpurOffset3", frm.txtbox_SP_Offset3.Text)


        Parser_ReplaceAllVariables = Rule



    End Function


    Function Parser_ReplaceSpaces(Rule As String) As String
        Dim i As Integer, InQuote As Boolean, Buffer As String, j As Integer, NumFixChar As Integer, FixChar(19) As String
        '   Fuction does the following
        '   1.  If a full quoted string, remove all quote and consider it inside a quote
        '   2.  Inside a quote, it swaps spaces " " and pound "#"
        '   3.  Removes any Extra spaces, but before a "-" be careful for negative numbers.


        '   Fix if this is a pure quote
        InQuote = False
        If Left(Rule, 1) = "'" Then
            Rule = Right(Rule, Len(Rule) - 1)
            InQuote = True
        End If


        If Right(Rule, 1) = "'" Then
            Rule = Left(Rule, Len(Rule) - 1)
        End If

        '   Replace any spaces in quotes with pound "#"
        For i = 1 To Len(Rule)
            Buffer = Mid(Rule, i, 1)

            If Buffer = "'" Then
                If InQuote = True Then
                    InQuote = False
                Else
                    InQuote = True
                End If
            End If

            If InQuote = True Then
                If Buffer = " " Then
                    Rule = Left(Rule, i - 1) + "#" + Right(Rule, Len(Rule) - i)
                ElseIf Buffer = "#" Then
                    Rule = Left(Rule, i - 1) + " " + Right(Rule, Len(Rule) - i)
                End If

            End If
        Next

        '   Remove Any Extra Spaces
        NumFixChar = 17
        FixChar(1) = " ^"
        FixChar(2) = "^ "
        FixChar(3) = " *"
        FixChar(4) = "* "
        FixChar(5) = " /"
        FixChar(6) = "/ "
        FixChar(7) = " +"
        FixChar(8) = "+ "
        FixChar(9) = "% "
        FixChar(10) = " %"
        FixChar(11) = " >"
        FixChar(12) = "> "
        FixChar(13) = " <"
        FixChar(14) = "< "
        FixChar(15) = "= "
        FixChar(16) = " ="
        FixChar(17) = "  "
        For j = 1 To NumFixChar
            i = InStr(Rule, FixChar(j))
            While i > 0
                If Left(FixChar(j), 1) = " " Then
                    Rule = Left(Rule, i - 1) + Right(Rule, Len(Rule) - i)
                Else
                    Rule = Left(Rule, i) + Right(Rule, Len(Rule) - i - 1)
                End If

                i = InStr(Rule, FixChar(j))
            End While
        Next j

        '   Now do a special replace for minus sign, as it also could be negative number.
        For i = 2 To Len(Rule) - 3
            If Mid(Rule, i, 2) = " -" And IsNumeric(Mid(Rule, i - 1, 1)) Then
                Rule = Left(Rule, i - 1) + Right(Rule, Len(Rule) - i)
            End If
            If Mid(Rule, i, 2) = "- " And IsNumeric(Mid(Rule, i + 2, 1)) Then
                Rule = Left(Rule, i) + Right(Rule, Len(Rule) - i - 1)
            End If
        Next

        Return Rule

    End Function

    Function FindLeftString(Input As String, Position As String) As String
        '   I need this function because I can't use the tLeft() function in the form
        Return Left(Input, Position)
    End Function
    Function FindRightString(Input As String, Position As String) As String
        '   I need this function because I can't use the Righ() function in the form
        Return Right(Input, Position)
    End Function

    Function Parser_ReplaceVariable(Rule As String, Variable As String, Value As String) As String
        Dim InQuote As Boolean, i As Integer

        '   Exit if variable not there
        If InStr(Rule, Variable) < 1 Then
            Parser_ReplaceVariable = Rule
            Exit Function
        End If

        '   This function takes the Rule and finds all instances of the string Variable and replaces with Value.  The exception is that it does NOT replace anything inside quotes
        Parser_ReplaceVariable = ""
        InQuote = False

        i = 1
        While i <= Len(Rule) + 1
            If Mid(Rule, i, 1) = "'" Then
                If InQuote = True Then
                    InQuote = False
                Else
                    InQuote = True
                End If
            End If
            If (i > Len(Rule) - Len(Variable) + 1) Or InQuote Then
                Parser_ReplaceVariable = Parser_ReplaceVariable + Mid(Rule, i, 1)
                i = i + 1
            ElseIf (Mid(Rule, i, Len(Variable)) = Variable) Then
                Parser_ReplaceVariable = Parser_ReplaceVariable + Value
                i = i + Len(Variable)
            Else
                Parser_ReplaceVariable = Parser_ReplaceVariable + Mid(Rule, i, 1)
                i = i + 1
            End If
        End While

        Return Parser_ReplaceVariable
    End Function

    Function Parser_FindOperandRight(buffer) As String
        Dim Operand(12) As String, NumOperands As Integer, i As Integer, j As Integer
        Dim Char1 As String, Char2 As String
        Operand(1) = "^"
        Operand(2) = "*"
        Operand(3) = "/"
        Operand(4) = "+"
        Operand(5) = "-"
        Operand(6) = "%"
        Operand(7) = "<>"
        Operand(8) = ">="
        Operand(9) = "<="
        Operand(10) = ">"
        Operand(11) = "<"
        Operand(12) = "="
        NumOperands = 12

        Parser_FindOperandRight = 0

        For j = 1 To NumOperands
            For i = Len(buffer) - Len(Operand(j)) + 1 To 2 Step -1
                If Mid(buffer, i, Len(Operand(j))) = Operand(j) Then
                    If (i > Parser_FindOperandRight) Then
                        Char1 = Mid(buffer, i - 1, 1)
                        If Not (Operand(j) = "+") And Not (Operand(j) = "-") Then
                            Parser_FindOperandRight = i
                        Else
                            '   Ensure that there is no exponential notation like 5e-2 or 3E+04

                            If (i > 2) Then
                                Char2 = Mid(buffer, i - 2, 1)
                            Else
                                Char2 = "No"
                            End If

                            If ((Char1 = "e") Or (Char1 = "E")) And IsNumeric(Char2) Then
                                '   Don't count this, it is an exponential,not an operator
                            Else
                                Parser_FindOperandRight = i
                            End If
                        End If
                    End If
                End If
            Next
        Next

    End Function

    Function Parser_FindOperandLeft(buffer) As String
        Dim Operand(12) As String, NumOperands As Integer, i As Integer, j As Integer
        Operand(1) = "^"
        Operand(2) = "*"
        Operand(3) = "/"
        Operand(4) = "%"
        Operand(5) = "<>"
        Operand(6) = ">="
        Operand(7) = "<="
        Operand(8) = ">"
        Operand(9) = "<"
        Operand(10) = "="
        Operand(11) = "+"
        Operand(12) = "-"
        NumOperands = 12

        Parser_FindOperandLeft = Len(buffer) + 1

        For j = 1 To NumOperands
            For i = 2 To Len(buffer) - Len(Operand(j)) + 1
                If Mid(buffer, i, Len(Operand(j))) = Operand(j) Then
                    '   Make sure that it does not get tripped up by "E" or "e" for exponential notation
                    If (i < Parser_FindOperandLeft) And (Mid(buffer, i - 1, 1) <> "e") And (Mid(buffer, i - 1, 1) <> "E") Then
                        Parser_FindOperandLeft = i
                    End If
                End If

            Next
        Next

    End Function

    Function Parser_ReplaceTICSProFields(FileName As String, Command As String, PLLNumber As String, VCONumber As String, OutputNumber As String) As String
        Dim TICSProFileInfo As String, TICSProField As String, i As Integer, CommandIndex As Integer, MidChar As String


        '   Replace ComboBoxes

        Parser_ReplaceTICSProFields = Command

        '   Replace PLL, VCO, and Output
        While InStr(Parser_ReplaceTICSProFields, "{") > 0
            '   Find Next Command String
            CommandIndex = InStr(Parser_ReplaceTICSProFields, "{")

            '   Get the TICSProField
            TICSProField = ""
            For i = CommandIndex + 1 To Len(Parser_ReplaceTICSProFields)
                MidChar = Mid(Parser_ReplaceTICSProFields, i, 1)

                If MidChar = "}" Then
                    Exit For
                Else
                    TICSProField = TICSProField + MidChar
                End If
            Next


            '   Get the TICSProFileInfo
            If TICSProField = "PLL" Then
                TICSProFileInfo = PLLNumber
            ElseIf TICSProField = "VCO" Then
                TICSProFileInfo = VCONumber
            ElseIf TICSProField = "Output" Then
                TICSProFileInfo = OutputNumber
            ElseIf TICSProField = "UserSelect1" Then
                TICSProFileInfo = CStr(frmTICSProImport.cmb_TICSPro_UserSelect1.SelectedIndex)
            ElseIf TICSProField = "UserSelect2" Then
                TICSProFileInfo = CStr(frmTICSProImport.cmb_TICSPro_UserSelect2.SelectedIndex)
            ElseIf TICSProField = "UserSelect3" Then
                TICSProFileInfo = CStr(frmTICSProImport.cmb_TICSPro_UserSelect3.SelectedIndex)
            ElseIf TICSProField = "UserSelect4" Then
                TICSProFileInfo = CStr(frmTICSProImport.cmb_TICSPro_UserSelect4.SelectedIndex)
            Else
                TICSProFileInfo = GetTICSProFileInfo(FileName, TICSProField)
            End If

            '   Replace all instances with the TICSPro FileInfo
            Parser_ReplaceTICSProFields = Parser_ReplaceVariable(Parser_ReplaceTICSProFields, "{" + TICSProField + "}", TICSProFileInfo)
        End While

        Return Parser_ReplaceTICSProFields

    End Function


    Function GetTICSProFileInfo(FileName As String, SearchValue As String) As String
        Dim Buffer As String, Block As String, SearchBlock As String, RegisterValue As Long, RegisterStart As Integer, RegisterEnd As Integer

        Buffer = ""


        FileOpen(1, FileName, OpenMode.Input)

        '   Create the SearchBlock From Search Value
        If SearchValue = "[PLLATINUM SIM]" Or SearchValue = "[PLL1 SIM]" Or SearchValue = "[PLL2 SIM]" Or SearchValue = "[PLL3 SIM]" Or SearchValue = "[PLL4 SIM]" Or SearchValue = "[PLL5 SIM]" Then
            While Not EOF(1)
                Input(1, Buffer)
                If Buffer = SearchValue Then
                    GetTICSProFileInfo = SearchValue
                    FileClose(1)
                    Return GetTICSProFileInfo
                End If
            End While
            FileClose(1)
            Return "NULL"
        ElseIf InStr(SearchValue, "[") Then
            SearchBlock = Left(SearchValue, InStr(SearchValue, "[") - 1)


            While Not EOF(1)
                Input(1, Buffer)
                If Right(Buffer, Len(SearchBlock)) = SearchBlock Then
                    Input(1, Buffer)
                    Buffer = Right(Buffer, Len(Buffer) - InStr(Buffer, "="))

                    Block = Left(SearchValue, Len(SearchValue) - 1)
                    Block = Right(Block, Len(Block) - InStr(Block, "["))

                    If InStr(Block, ":") > 0 Then
                        RegisterEnd = CInt(Left(Block, InStr(Block, ":") - 1))
                        RegisterStart = CInt(Right(Block, Len(Block) - InStr(Block, ":")))
                    Else
                        RegisterStart = CInt(Block)
                        RegisterEnd = CInt(Block)
                    End If

                    RegisterValue = CLng(Buffer)
                    RegisterValue = RegisterValue Mod 2 ^ (RegisterEnd + 1)
                    RegisterValue = Math.Floor((RegisterValue * 1.0 + 0.01) / 2 ^ (RegisterStart))
                    GetTICSProFileInfo = CStr(RegisterValue)
                    FileClose(1)
                    Return GetTICSProFileInfo
                End If
            End While

        Else
            SearchBlock = SearchValue + "="
            While Not EOF(1)
                Input(1, Buffer)
                If Left(Buffer, Len(SearchBlock)) = SearchBlock Then
                    GetTICSProFileInfo = Right(Buffer, Len(Buffer) - Len(SearchBlock))
                    FileClose(1)
                    Return GetTICSProFileInfo
                End If
            End While
        End If
        FileClose(1)
        Return "NULL"
    End Function
    Function GetTICSPROSmartListValue(SmartList As String, Value As Integer) As Integer
        Dim ListValues() As String, i As Integer

        ListValues = SmartList.Split(",")

        For i = 1 To ListValues.Count
            '   Watch out  First item is String "SmartList"
            If CInt(ListValues(i)) = Value Then
                Return i
            End If
        Next
        Return -1
    End Function
    Function Parser_EvaluateRule(Rule As String) As String
        Dim i As Integer, Index As Integer, Block As String, LeftRule As String, RightRule As String

        While InStr(Rule, "(") > 0
            '   Scan through and keep track of last "(" then grab the rule when you see a ")"
            Index = -1
            For i = 1 To Len(Rule)
                If Mid(Rule, i, 1) = "(" Then Index = i
                If Mid(Rule, i, 1) = ")" Then
                    LeftRule = Left(Rule, Index - 1)
                    RightRule = Right(Rule, Len(Rule) - i)
                    Block = Mid(Rule, Index + 1, i - Index - 1)
                    Rule = LeftRule + Parser_EvaluateBlock(Block) + RightRule

                    Exit For
                End If
            Next
        End While

        Parser_EvaluateRule = Parser_EvaluateBlock(Rule)
        Return Parser_EvaluateRule
    End Function

    Function Parser_EvaluateBlock(Rule As String) As String
        Dim i As Integer, j As Integer, k As Integer, RuleList() As String, Buffer As String, Arg1 As Double, Arg2 As Double, Place As Integer
        Dim BufferRight As String, BufferLeft As String, LeftOperand As String, RightOperand As String, Result As String, Buffer2 As String, ValidPlace As Boolean
        Dim Logical(11) As String
        Dim Conditional(11) As String
        Dim Operand(12) As String, NumOperands As Integer
        Dim SpecialFunction(5) As String, NumSpecialFunctions As Integer

        '   Parse with " "
        RuleList = Rule.Split(" ")
        Parser_EvaluateBlock = ""

        '   Define Operands, Negative needs to be last so we don't get tripped up with things like 5/(10-7)
        Operand(1) = "^"
        Operand(2) = "*"
        Operand(3) = "/"
        Operand(4) = "%"
        Operand(5) = "<>"
        Operand(6) = ">="
        Operand(7) = "<="
        Operand(8) = ">"
        Operand(9) = "<"
        Operand(10) = "="
        Operand(11) = "+"
        Operand(12) = "-"
        NumOperands = 12

        '   Define Special Functions
        SpecialFunction(1) = "LOG"
        SpecialFunction(2) = "SQRT"
        SpecialFunction(3) = "ROUND"
        SpecialFunction(4) = "CEILING"
        SpecialFunction(5) = "FLOOR"
        NumSpecialFunctions = 5

        '   Go through Each Rule in the list
        For i = 0 To RuleList.Length - 1
            Buffer = RuleList(i)

            If InStr(Buffer, "'") > 0 Then
                Place = 0
            Else
                '   Go Through All the Special Functions.  Insist there is a parenthesis after it, so we don't do things like confuse "LOGICLK" and "LOG"
                For j = 1 To NumSpecialFunctions
                    Place = InStr(Buffer, SpecialFunction(j))

                    While Place > 0
                        BufferLeft = Left(Buffer, Place - 1)
                        BufferRight = Right(Buffer, Len(Buffer) - Len(SpecialFunction(j)) - Place + 1)
                        RightOperand = Left(BufferRight, Parser_FindOperandLeft(BufferRight) - 1)
                        BufferRight = Right(BufferRight, Len(BufferRight) - Len(RightOperand))

                        '   Watch out for nonumeric Arg1.  For instance LOG(3) vs. LOGICLK
                        Result = "-1"
                        If IsNumeric(RightOperand) Then
                            Arg1 = CDbl(RightOperand)
                            Select Case SpecialFunction(j)
                                Case "LOG"
                                    Result = CStr(Math.Log10(Arg1))
                                Case "SQRT"
                                    Result = CStr(Math.Sqrt(Arg1))
                                Case "ROUND"
                                    Result = CStr(Math.Round(Arg1))
                                Case "CEILING"
                                    Result = CStr(Math.Ceiling(Arg1))
                                Case "FLOOR"
                                    Result = CStr(Math.Floor(Arg1))
                            End Select
                            Buffer = BufferLeft + Result + BufferRight
                            RuleList(i) = Buffer
                            Place = InStr(Buffer, SpecialFunction(j))
                        Else
                            Place = 0
                        End If

                    End While
                Next

                '   Do all the two operation algebraic functions
                For j = 1 To NumOperands

                    Place = InStr(Buffer, Operand(j))
                    If IsNumeric(Buffer) Then
                        Place = 0
                        RuleList(i) = Buffer
                        Exit For
                    End If

                    While Place > 0


                        ValidPlace = False
                        Buffer2 = Buffer

                        While Not (ValidPlace)
                            Place = InStr(Buffer2, Operand(j))
                            ValidPlace = True
                            '   Cannot have a place of 1
                            If (1 = Place) Then
                                ValidPlace = False
                                Buffer2 = Right(Buffer2, Len(Buffer2) - 1)
                                '   Cannot have '+' or '-' with an exponential
                            ElseIf (Mid(Buffer2, Place - 1, 1) = "e" Or Mid(Buffer2, Place - 1, 1) = "E") And (Operand(j) = "+" Or Operand(j) = "-") Then
                                ValidPlace = False
                                Buffer2 = Right(Buffer2, Len(Buffer2) - Place)
                            End If
                        End While
                        Place = Place + Len(Buffer) - Len(Buffer2)

                        BufferLeft = Left(Buffer, Place - 1)
                        LeftOperand = Right(BufferLeft, Len(BufferLeft) - Parser_FindOperandRight(BufferLeft))
                        BufferLeft = Left(BufferLeft, Len(BufferLeft) - Len(LeftOperand))
                        '   Don't get fooled with a + or - sign with nothing on the left
                        Arg1 = CDbl(LeftOperand)


                        BufferRight = Right(Buffer, Len(Buffer) - Len(Operand(j)) - Place + 1)
                        RightOperand = Left(BufferRight, Parser_FindOperandLeft(BufferRight) - 1)
                        BufferRight = Right(BufferRight, Len(BufferRight) - Len(RightOperand))
                        Arg2 = CDbl(RightOperand)

                        Result = "Fail"

                        Select Case Operand(j)
                            Case "^"
                                Result = CStr(Math.Pow(Arg1, Arg2))
                            Case "*"
                                Result = CStr(Arg1 * Arg2)
                            Case "/"
                                If Math.Abs(Arg2) > 0.000000000001 Then
                                    Result = CStr(Arg1 / Arg2)
                                Else
                                    Result = "0"
                                End If
                            Case "+"
                                Result = CStr(Arg1 + Arg2)
                            Case "-"
                                Result = CStr(Arg1 - Arg2)
                            Case "%"
                                Result = CInt(Arg1) Mod CInt(Arg2)
                            Case ">"
                                If (Arg1 > Arg2) Then
                                    Result = "True"
                                Else
                                    Result = "False"
                                End If
                            Case "<"
                                If (Arg1 < Arg2) Then
                                    Result = "True"
                                Else
                                    Result = "False"
                                End If
                            Case "<>"
                                If Math.Abs(Arg1 - Arg2) > 0.0001 Then
                                    Result = "True"
                                Else
                                    Result = "False"
                                End If
                            Case ">="
                                If Arg1 > Arg2 - 0.0001 Then
                                    Result = "True"
                                Else
                                    Result = "False"
                                End If
                            Case "<="
                                If Arg1 < Arg2 + 0.0001 Then
                                    Result = "True"
                                Else
                                    Result = "False"
                                End If
                            Case "="
                                If Math.Abs(Arg1 - Arg2) < 0.0001 Then
                                    Result = "True"
                                Else
                                    Result = "False"
                                End If
                        End Select

                        If IsNumeric(Result) And (InStr(Result, "e") > 0 Or InStr(Result, "E") > 0) Then
                            Result = CDbl(Result).ToString("#.##############")
                        End If
                        Buffer = BufferLeft + Result + BufferRight
                        RuleList(i) = Buffer

                        If IsNumeric(Buffer) Then
                            '   Don't Get fooled by a negative number like -5
                            Place = 0
                        Else
                            Place = InStr(Buffer, Operand(j))
                        End If

                    End While

                Next
            End If



            If Parser_EvaluateBlock = "" Then
                Parser_EvaluateBlock = RuleList(i)
            Else
                Parser_EvaluateBlock = Parser_EvaluateBlock + " " + RuleList(i)
            End If

        Next



        '   Do Logical Statements
        i = 0

        While i < RuleList.Length
            Buffer = RuleList(i)
            If RuleList(i) = "AND" Then
                If RuleList(i - 1) = "True" And RuleList(i + 1) = "True" Then
                    RuleList(i - 1) = "True"
                Else
                    RuleList(i - 1) = "False"
                End If
                RuleList(i) = "Null"
                RuleList(i + 1) = "Null"
                i = i - 1
            ElseIf RuleList(i) = "OR" Then
                If RuleList(i - 1) = "True" Or RuleList(i + 1) = "True" Then
                    RuleList(i - 1) = "True"
                Else
                    RuleList(i - 1) = "False"
                End If
                RuleList(i) = "Null"
                RuleList(i + 1) = "Null"
                i = i - 1
            ElseIf RuleList(i) = "XOR" Then
                If RuleList(i - 1) <> RuleList(i + 1) Then
                    RuleList(i - 1) = "True"
                Else
                    RuleList(i - 1) = "False"
                End If
                RuleList(i) = "Null"
                RuleList(i + 1) = "Null"
                i = i - 1
            ElseIf RuleList(i) = "NOT" Then
                If RuleList(i + 1) = "False" Then
                    RuleList(i) = "True"
                Else
                    RuleList(i) = "False"
                End If
                RuleList(i + 1) = "Null"
                i = i + 1
            ElseIf RuleList(i) = "MERGE" Then
                RuleList(i - 1) = RuleList(i - 1) + RuleList(i + 1)
                RuleList(i) = "Null"
                RuleList(i + 1) = "Null"
                i = i - 1
            Else
                i = i + 1
            End If

            '   Trim All The Nulls out of the List if an operation was made
            For j = 0 To RuleList.Length - 1
                If RuleList(j) = "Null" Then
                    For k = j To RuleList.Length - 1
                        If RuleList(k) <> "Null" Then
                            RuleList(j) = RuleList(k)
                            RuleList(k) = "Null"
                            Exit For
                        End If
                    Next
                End If
            Next
            Buffer = ""
            For j = 0 To RuleList.Length - 1
                Buffer = Buffer + " " + RuleList(j)
            Next
        End While


        '   Do Conditional Statements
        If RuleList(0) = "IF" Then
            Parser_EvaluateBlock = "IF_STATEMENT_NOT_SATISFIED"
            For i = 1 To RuleList.Length - 1
                If RuleList(i) = "ELSE" Then
                    Parser_EvaluateBlock = RuleList(i + 1)
                    Exit For
                ElseIf RuleList(i) = "THEN" And RuleList(i - 1) = "True" Then
                    Parser_EvaluateBlock = RuleList(i + 1)
                    Exit For
                End If
            Next

        Else
            Parser_EvaluateBlock = RuleList(0)
        End If

        If (Parser_EvaluateBlock = "NULL") Then
            Parser_EvaluateBlock = ""
        End If

        Return Parser_EvaluateBlock

    End Function


End Module

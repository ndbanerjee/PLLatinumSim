' PLLatinum Sim - PLL Simulation and Design Tool
' Copyright © 2025 Texas Instruments Incorporated - https://www.ti.com/
' SPDX-License-Identifier: MPL-2.0
' 
' This Source Code Form is subject to the terms of the Mozilla Public
' License, v. 2.0. If a copy of the MPL was not distributed with this
' file, You can obtain one at https://mozilla.org/MPL/2.0/.

Imports System.Globalization

Module UtilityFunctions
    ReadOnly Numberformat As String = CultureInfo.CurrentCulture.NumberFormat.NumberDecimalSeparator
    '   Save a Variable to Know if Comma is used for Period
    Public DecimalNumberFormat As Boolean = True

    Public Function CheckDecimalNumberFormat()
        If Numberformat = "." Then
            CheckDecimalNumberFormat = True
        Else
            CheckDecimalNumberFormat = False
        End If
    End Function

    Public Function ParseAsDouble(Expression As String) As Double
        Static Dim invariantCulture As CultureInfo = New CultureInfo("en-US", useUserOverride:=False)
        Dim Result As Double

        Expression = Expression.Replace(",", ".")
        Result = 0
        If Not Double.TryParse(Expression, NumberStyles.Number, invariantCulture, Result) Then
            Throw New System.FormatException("Requested Invariant Culture double but expression """ & Expression & """ is not an invariant culture double!")
        End If
        ParseAsDouble = Result

    End Function


    Public Function LanguageFixExpression(Expression As String) As String
        Dim Buffer As String
        If DecimalNumberFormat Then
            Return Expression
        Else
            Buffer = Expression.Replace(".", ",")
            Return Buffer
        End If
    End Function

    Public Function ReplaceCharacter(Input As String, SearchString As String, SwapString As String)
        '   This function goes through a string and swaps the searchstring for the swap string.  Useful in file reading where certain characters are forbidden
        Dim i As Integer
        ReplaceCharacter = ""
        For i = 1 To Len(Input)
            If Mid(Input, i, 1) = SearchString Then
                ReplaceCharacter = ReplaceCharacter + SwapString
            Else
                ReplaceCharacter = ReplaceCharacter + Mid(Input, i, 1)
            End If
        Next
        Return ReplaceCharacter
    End Function
    Public Function Parser_FixExpressionFromImport(Expression As String) As String
        Dim NewExpression As String

        '   Replace Forbidden characters
        NewExpression = ReplaceCharacter(Expression, "~", ">")
        NewExpression = ReplaceCharacter(NewExpression, "$", "<")
        NewExpression = Parser_ReplaceSpaces(NewExpression)

        Return NewExpression

    End Function
    Public Function CommaAmpersandConvert(Input As String) As String
        '   This function is for file reading so that comma delimited strings do not get read in as multiple items
        '   It goes through the Input.  If it finds any commas, it replaces to ampersands, if it finds any ampersands, it replaces with commas
        Dim i As Integer, Buffer As String
        Buffer = ""
        For i = 1 To Len(Input)
            If Mid(Input, i, 1) = "," Then
                Buffer = Buffer + "&"
            ElseIf Mid(Input, i, 1) = "&" Then
                Buffer = Buffer + ","
            Else
                Buffer = Buffer + Mid(Input, i, 1)
            End If
        Next

        CommaAmpersandConvert = Buffer
        Return CommaAmpersandConvert
    End Function

End Module

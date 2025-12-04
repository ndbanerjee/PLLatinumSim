' PLLatinum Sim - PLL Simulation and Design Tool
' Copyright © 2025 Texas Instruments Incorporated - https://www.ti.com/
' SPDX-License-Identifier: MPL-2.0
' 
' This Source Code Form is subject to the terms of the Mozilla Public
' License, v. 2.0. If a copy of the MPL was not distributed with this
' file, You can obtain one at https://mozilla.org/MPL/2.0/.

Public NotInheritable Class AboutBox1

    Private Sub AboutBox1_Load(ByVal sender As System.Object, ByVal e As System.EventArgs) Handles MyBase.Load
        ' Set the title of the form.
        Dim ApplicationTitle As String
        If My.Application.Info.Title <> "" Then
            ApplicationTitle = My.Application.Info.Title
        Else
            ApplicationTitle = System.IO.Path.GetFileNameWithoutExtension(My.Application.Info.AssemblyName)
        End If
        Me.Text = String.Format("About {0}", ApplicationTitle)
        ' Initialize all of the text displayed on the About Box.
        ' TODO: Customize the application's assembly information in the "Application" pane of the project 
        '    properties dialog (under the "Project" menu).
        Me.lbl_AboutBox_ProductName.Text = My.Application.Info.ProductName
        Me.lbl_AboutBox_Copyright.Text = My.Application.Info.Copyright

        Me.lbl_AboutBox_ProgramVersion.Text = String.Format("Program Version:     {0}", My.Application.Info.Version.ToString)
        'Me.lbl_AboutBox_DatabaseVersion.Text is set when part is loaded.
        Me.txtbox_AboutBox_Description.Text = My.Application.Info.Description
        If Me.txtbox_AboutBox_Description.Text = "" Then
            Me.txtbox_AboutBox_Description.Hide()
        Else
            Me.txtbox_AboutBox_Description.Text += vbNewLine & vbNewLine &
"The Source Code Form of this application is available at 
https://git.ti.com/cgit/pllatinum-sim/pllatinum-sim-public/, and is 
subject to the terms of the Mozilla Public License, v. 2.0. If a copy 
of the MPL was not distributed with this application or is not 
included in the source repository, You can obtain one at 
https://mozilla.org/MPL/2.0/."
        End If


    End Sub

    Private Sub OKButton_Click(ByVal sender As System.Object, ByVal e As System.EventArgs) Handles OKButton.Click
        Me.Close()
    End Sub

End Class

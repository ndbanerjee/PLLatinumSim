' PLLatinum Sim - PLL Simulation and Design Tool
' Copyright © 2025 Texas Instruments Incorporated - https://www.ti.com/
' SPDX-License-Identifier: MPL-2.0
' 
' This Source Code Form is subject to the terms of the Mozilla Public
' License, v. 2.0. If a copy of the MPL was not distributed with this
' file, You can obtain one at https://mozilla.org/MPL/2.0/.

<Global.Microsoft.VisualBasic.CompilerServices.DesignerGenerated()>
Partial Class AboutBox1
    Inherits System.Windows.Forms.Form

    'Form overrides dispose to clean up the component list.
    <System.Diagnostics.DebuggerNonUserCode()>
    Protected Overrides Sub Dispose(ByVal disposing As Boolean)
        Try
            If disposing AndAlso components IsNot Nothing Then
                components.Dispose()
            End If
        Finally
            MyBase.Dispose(disposing)
        End Try
    End Sub


    'Required by the Windows Form Designer
    Private components As System.ComponentModel.IContainer

    'NOTE: The following procedure is required by the Windows Form Designer
    'It can be modified using the Windows Form Designer.  
    'Do not modify it using the code editor.
    <System.Diagnostics.DebuggerStepThrough()>
    Private Sub InitializeComponent()
        Me.txtbox_AboutBox_Description = New System.Windows.Forms.TextBox()
        Me.OKButton = New System.Windows.Forms.Button()
        Me.lbl_AboutBox_ProductName = New System.Windows.Forms.Label()
        Me.lbl_AboutBox_ProgramVersion = New System.Windows.Forms.Label()
        Me.lbl_AboutBox_DatabaseVersion = New System.Windows.Forms.Label()
        Me.lbl_AboutBox_Copyright = New System.Windows.Forms.Label()
        Me.PictureBox1 = New System.Windows.Forms.PictureBox()
        CType(Me.PictureBox1, System.ComponentModel.ISupportInitialize).BeginInit()
        Me.SuspendLayout()
        '
        'txtbox_AboutBox_Description
        '
        Me.txtbox_AboutBox_Description.Anchor = CType((System.Windows.Forms.AnchorStyles.Bottom Or System.Windows.Forms.AnchorStyles.Right), System.Windows.Forms.AnchorStyles)
        Me.txtbox_AboutBox_Description.BackColor = System.Drawing.SystemColors.ControlLightLight
        Me.txtbox_AboutBox_Description.Location = New System.Drawing.Point(27, 177)
        Me.txtbox_AboutBox_Description.Margin = New System.Windows.Forms.Padding(6, 3, 3, 3)
        Me.txtbox_AboutBox_Description.Multiline = True
        Me.txtbox_AboutBox_Description.Name = "txtbox_AboutBox_Description"
        Me.txtbox_AboutBox_Description.ReadOnly = True
        Me.txtbox_AboutBox_Description.ScrollBars = System.Windows.Forms.ScrollBars.Both
        Me.txtbox_AboutBox_Description.Size = New System.Drawing.Size(502, 125)
        Me.txtbox_AboutBox_Description.TabIndex = 0
        Me.txtbox_AboutBox_Description.TabStop = False
        Me.txtbox_AboutBox_Description.Text = "Ver 7-8-2015:  Original Release"
        '
        'OKButton
        '
        Me.OKButton.Anchor = CType((System.Windows.Forms.AnchorStyles.Bottom Or System.Windows.Forms.AnchorStyles.Right), System.Windows.Forms.AnchorStyles)
        Me.OKButton.DialogResult = System.Windows.Forms.DialogResult.Cancel
        Me.OKButton.Location = New System.Drawing.Point(454, 321)
        Me.OKButton.Name = "OKButton"
        Me.OKButton.Size = New System.Drawing.Size(75, 26)
        Me.OKButton.TabIndex = 0
        Me.OKButton.Text = "&OK"
        '
        'lbl_AboutBox_ProductName
        '
        Me.lbl_AboutBox_ProductName.AutoSize = True
        Me.lbl_AboutBox_ProductName.Font = New System.Drawing.Font("Microsoft Sans Serif", 14.25!, System.Drawing.FontStyle.Regular, System.Drawing.GraphicsUnit.Point, CType(0, Byte))
        Me.lbl_AboutBox_ProductName.Location = New System.Drawing.Point(23, 82)
        Me.lbl_AboutBox_ProductName.Name = "lbl_AboutBox_ProductName"
        Me.lbl_AboutBox_ProductName.Size = New System.Drawing.Size(126, 24)
        Me.lbl_AboutBox_ProductName.TabIndex = 3
        Me.lbl_AboutBox_ProductName.Text = "ProductName"
        '
        'lbl_AboutBox_ProgramVersion
        '
        Me.lbl_AboutBox_ProgramVersion.AutoSize = True
        Me.lbl_AboutBox_ProgramVersion.Location = New System.Drawing.Point(24, 137)
        Me.lbl_AboutBox_ProgramVersion.Name = "lbl_AboutBox_ProgramVersion"
        Me.lbl_AboutBox_ProgramVersion.Size = New System.Drawing.Size(81, 13)
        Me.lbl_AboutBox_ProgramVersion.TabIndex = 5
        Me.lbl_AboutBox_ProgramVersion.Text = "ProgramVersion"
        '
        'lbl_AboutBox_DatabaseVersion
        '
        Me.lbl_AboutBox_DatabaseVersion.AutoSize = True
        Me.lbl_AboutBox_DatabaseVersion.Location = New System.Drawing.Point(24, 150)
        Me.lbl_AboutBox_DatabaseVersion.Name = "lbl_AboutBox_DatabaseVersion"
        Me.lbl_AboutBox_DatabaseVersion.Size = New System.Drawing.Size(88, 13)
        Me.lbl_AboutBox_DatabaseVersion.TabIndex = 6
        Me.lbl_AboutBox_DatabaseVersion.Text = "DatabaseVersion"
        '
        'lbl_AboutBox_Copyright
        '
        Me.lbl_AboutBox_Copyright.AutoSize = True
        Me.lbl_AboutBox_Copyright.Font = New System.Drawing.Font("Microsoft Sans Serif", 12.0!, System.Drawing.FontStyle.Regular, System.Drawing.GraphicsUnit.Point, CType(0, Byte))
        Me.lbl_AboutBox_Copyright.Location = New System.Drawing.Point(23, 106)
        Me.lbl_AboutBox_Copyright.Name = "lbl_AboutBox_Copyright"
        Me.lbl_AboutBox_Copyright.Size = New System.Drawing.Size(76, 20)
        Me.lbl_AboutBox_Copyright.TabIndex = 7
        Me.lbl_AboutBox_Copyright.Text = "Copyright"
        '
        'PictureBox1
        '
        Me.PictureBox1.Image = Global.TIPLLatinumSim.My.Resources.Resources.TexasInstrumentsHorizontal
        Me.PictureBox1.Location = New System.Drawing.Point(27, 13)
        Me.PictureBox1.Name = "PictureBox1"
        Me.PictureBox1.Size = New System.Drawing.Size(491, 66)
        Me.PictureBox1.SizeMode = System.Windows.Forms.PictureBoxSizeMode.StretchImage
        Me.PictureBox1.TabIndex = 8
        Me.PictureBox1.TabStop = False
        '
        'AboutBox1
        '
        Me.AutoScaleDimensions = New System.Drawing.SizeF(6.0!, 13.0!)
        Me.AutoScaleMode = System.Windows.Forms.AutoScaleMode.Font
        Me.CancelButton = Me.OKButton
        Me.ClientSize = New System.Drawing.Size(541, 359)
        Me.Controls.Add(Me.PictureBox1)
        Me.Controls.Add(Me.lbl_AboutBox_Copyright)
        Me.Controls.Add(Me.lbl_AboutBox_DatabaseVersion)
        Me.Controls.Add(Me.lbl_AboutBox_ProgramVersion)
        Me.Controls.Add(Me.lbl_AboutBox_ProductName)
        Me.Controls.Add(Me.txtbox_AboutBox_Description)
        Me.Controls.Add(Me.OKButton)
        Me.FormBorderStyle = System.Windows.Forms.FormBorderStyle.FixedDialog
        Me.MaximizeBox = False
        Me.MinimizeBox = False
        Me.Name = "AboutBox1"
        Me.Padding = New System.Windows.Forms.Padding(9)
        Me.ShowInTaskbar = False
        Me.StartPosition = System.Windows.Forms.FormStartPosition.CenterParent
        Me.Text = "AboutBox1"
        CType(Me.PictureBox1, System.ComponentModel.ISupportInitialize).EndInit()
        Me.ResumeLayout(False)
        Me.PerformLayout()

    End Sub
    Friend WithEvents txtbox_AboutBox_Description As System.Windows.Forms.TextBox
    Friend WithEvents OKButton As System.Windows.Forms.Button
    Friend WithEvents lbl_AboutBox_ProductName As System.Windows.Forms.Label
    Friend WithEvents lbl_AboutBox_ProgramVersion As System.Windows.Forms.Label
    Friend WithEvents lbl_AboutBox_DatabaseVersion As System.Windows.Forms.Label
    Friend WithEvents lbl_AboutBox_Copyright As System.Windows.Forms.Label
    Friend WithEvents PictureBox1 As PictureBox
End Class

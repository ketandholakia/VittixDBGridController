unit Vittix.DBGrid.Strings;

/// Every text the grid shows to end users. Translate these with any tool that
/// handles Delphi resource strings. Keep %s and %d placeholders in order.
/// Filter syntax (null, empty, @in:) and errors meant for developers are not
/// here: they are not translated.

interface

resourcestring
  // Shared
  SVittixOK = 'OK';
  SVittixCancel = 'Cancel';
  SVittixClose = 'Close';
  SVittixDelete = 'Delete';
  SVittixClearFilter = 'Clear Filter';
  SVittixSaveFiltersTitle = 'Save Current Filters';
  SVittixFilterSetNamePrompt = 'Filter set name:';
  SVittixOpenDatasetFirst = 'Open a dataset before filtering';
  SVittixFinishEditFirst = 'Post or cancel the dataset edit before filtering';
  SVittixClearSetFirst = 'Clear the saved/group filter before editing column filters';
  SVittixClearSearchFirst = 'Clear global search before editing column filters';

  // Grid and header menu
  SVittixEnableControllerFirst = 'Enable the grid controller before filtering';
  SVittixMenuSortAsc = 'Sort Ascending';
  SVittixMenuSortDesc = 'Sort Descending';
  SVittixMenuClearSort = 'Clear Sort';
  SVittixMenuFilter = 'Filter...';
  SVittixMenuFreeze = 'Freeze up to here';
  SVittixMenuFreezeRight = 'Freeze from here to the right';
  SVittixMenuUnfreeze = 'Unfreeze';
  SVittixMenuChooseColumns = 'Choose Columns...';
  SVittixMenuColumnSettings = 'Column Settings...';
  SVittixMenuAutoFitColumn = 'Auto-fit Column';
  SVittixMenuAutoFitAll = 'Auto-fit All';
  SVittixSelectionUnloaded =
    'The selection contains rows from pages that are no longer loaded; ' +
    'refresh the selection before deleting.';
  SVittixSelectionStale =
    'The selection contains rows that are no longer available; refresh ' +
    'the selection before deleting.';

  // Footer
  SVittixFooterFilterSet = 'Filter set: %s';
  SVittixFooterUnnamedFilter = 'Unsaved filter';
  SVittixFooterServer = 'Server filter (%s)';
  SVittixFooterExactServer = 'Exact server filter (%s)';
  SVittixFooterFallback = 'Client filter (fallback)';
  SVittixFooterFindNoMatch = 'Find: %s (no match)';
  SVittixFooterFind = 'Find: %s';
  SVittixCount = 'Count';
  SVittixSum = 'Sum';
  SVittixAverage = 'Average';
  SVittixMinimum = 'Minimum';
  SVittixMaximum = 'Maximum';
  SVittixClearAggregation = 'Clear aggregation';
  SVittixAggregation = 'Aggregation';
  SVittixExpression = 'Expression';
  SVittixMenuClearAggregation = '&Clear aggregation';
  SVittixMenuClearAllAggregations = 'Clear &all aggregations';
  SVittixMenuCopyAggregation = '&Copy aggregation';
  SVittixMenuCopyAllAggregations = 'Copy &all aggregations';
  SVittixMenuCopySummary = 'Copy footer &summary';
  SVittixOverflow = 'Overflow';
  SVittixSumValue = 'Sum: %s';
  SVittixInvalidValue = 'Invalid value';
  SVittixUnsupported = 'Unsupported';
  SVittixCountValue = 'Count: %s';

  // Filter operators
  SVittixOpContains = 'Contains';
  SVittixOpEquals = 'Equals';
  SVittixOpStartsWith = 'Starts With';
  SVittixOpEndsWith = 'Ends With';
  SVittixOpDoesNotContain = 'Does Not Contain';
  SVittixOpNotEquals = 'Not Equals';
  SVittixOpGreaterThan = 'Greater Than';
  SVittixOpGreaterOrEqual = 'Greater or Equal';
  SVittixOpLessThan = 'Less Than';
  SVittixOpLessOrEqual = 'Less or Equal';
  SVittixOpBetween = 'Between';
  SVittixOpNotBetween = 'Not Between';
  SVittixOpIsNull = 'Is Null';
  SVittixOpIsNotNull = 'Is Not Null';
  SVittixOpIsEmpty = 'Is Empty';
  SVittixOpIsNotEmpty = 'Is Not Empty';
  SVittixOpInList = 'In List';
  SVittixOpNotInList = 'Not In List';

  // Filter popup
  SVittixBlankValue = '(Blank)';
  SVittixSelectAllValues = '(Select all)';
  SVittixFilterFor = 'Filter for "%s":';
  SVittixFilterColumn = 'Filter Column';
  SVittixClearHistory = 'Clear History';
  SVittixSaved = 'Saved...';
  SVittixValueNotListed = 'Value must match one of the available items.';
  SVittixSearchValues = 'Search values...';
  SVittixCondition = 'Condition...';
  SVittixValues = 'Values...';
  SVittixListBlocked = 'Clear the saved filter set to change values.';
  SVittixSelectedOf = '%d of %d selected';
  SVittixSaveCurrentAsMenu = 'Save current as...';
  SVittixManage = 'Manage...';
  SVittixListIncomplete = '(list may be incomplete)';

  // Filter row
  SVittixCountSelected = '%d selected';
  SVittixCountExcluded = '%d excluded';
  SVittixFilterRowPrompt = 'Filter (Enter)';
  SVittixFilterRowHint = '%s: Enter applies; Esc reloads; Ctrl+Delete clears';
  SVittixFilterRowListHint = '%s: checklist filter; Ctrl+Delete clears';
  SVittixFilterChangedElsewhere = 'Filter changed elsewhere; press Escape to reload it';

  // Column chooser
  SVittixColumnChooser = 'Column Chooser';
  SVittixChooserSelectAll = '&Select All';
  SVittixChooserSelectNone = 'Select &None';
  SVittixChooserReset = '&Reset Layout';
  SVittixChooserGrow = 'Increase &Width';
  SVittixChooserShrink = 'Decrease Width';
  SVittixSearchColumns = 'Search columns';
  SVittixDragColumns = 'Drag items to reorder columns';
  SVittixColumnCount = '%d columns';
  SVittixOneMatch = '1 match';
  SVittixMatchCount = '%d matches';
  SVittixColumnNumber = 'Column %d';

  // Column settings
  SVittixColumnSettings = 'Column Settings';
  SVittixApply = 'Apply';
  SVittixResetFormatting = 'Reset Column';
  SVittixResetAllFormatting = 'Reset All Columns';
  SVittixResetFormattingHint = 'Restores captions, formats, fonts, colors and alignment';
  SVittixTabColumn = 'Column';
  SVittixTabAppearance = 'Appearance';
  SVittixTabFooterExport = 'Footer and Export';
  SVittixTabGrid = 'Grid';
  SVittixSetCaption = 'Caption:';
  SVittixSetWidth = 'Width:';
  SVittixSetFreeze = 'Freeze:';
  SVittixSetCellAlignment = 'Cell alignment:';
  SVittixSetTitleAlignment = 'Title alignment:';
  SVittixSetDisplayFormat = 'Display format:';
  SVittixSetHeaderBand = 'Header band:';
  SVittixSetHeaderBandHint = 'Group title above the column; use / for nested groups';
  SVittixSetWordWrap = 'Wrap long text (needs more than one line per row)';
  SVittixFreezeNone = 'Not frozen';
  SVittixFreezeLeft = 'Left edge';
  SVittixFreezeRight = 'Right edge';
  SVittixAlignDefault = 'Default';
  SVittixAlignLeft = 'Left';
  SVittixAlignCenter = 'Center';
  SVittixAlignRight = 'Right';
  SVittixSetCells = 'Cells';
  SVittixSetTitle = 'Title';
  SVittixSetFont = 'Font:';
  SVittixSetSize = 'Size:';
  SVittixSetBold = 'Bold';
  SVittixSetItalic = 'Italic';
  SVittixSetUnderline = 'Underline';
  SVittixSetStrikeOut = 'Strikeout';
  SVittixSetTextColor = 'Text color:';
  SVittixSetDefaultColor = 'Default';
  SVittixSetBackground = 'Background:';
  SVittixCopyAppearance = 'Use for All Columns';
  SVittixSetFooterTotal = 'Footer total:';
  SVittixNoTotal = 'None';
  SVittixSetTotalPrefix = 'Total prefix:';
  SVittixSetTotalSuffix = 'Total suffix:';
  SVittixSetTotalAffixHint = 'Added exactly as typed; include a space if you want one';
  SVittixSetIncludeExport = 'Include in exports';
  SVittixSetExportCaption = 'Export caption:';
  SVittixSetShowFooter = 'Show footer';
  SVittixSetStripes = 'Shade alternate rows';
  SVittixSetStripeColor = 'Shade color:';
  SVittixSetFilterRow = 'Show filter row';
  SVittixSetBands = 'Show header bands';
  SVittixSetRowLines = 'Lines per row:';
  SVittixSetPreview = 'Preview';
  SVittixKeepOneVisible = 'Keep at least one column visible.';

  // Saved filters dialog
  SVittixSavedFilters = 'Saved Filters';
  SVittixApplyClose = 'Apply && Close';
  SVittixSaveCurrentAs = 'Save Current As...';
  SVittixRename = 'Rename...';
  SVittixMoveUp = 'Move Up';
  SVittixMoveDown = 'Move Down';
  SVittixAddGroup = 'Add Group';
  SVittixDeleteGroup = 'Delete Group';
  SVittixAddCondition = 'Add Condition';
  SVittixUpdate = 'Update';
  SVittixEmptyGroup = 'Group %d: (empty - matches all)';
  SVittixGroupCondition = 'Group %d: %s %s';
  SVittixRenameSetTitle = 'Rename Filter Set';
  SVittixNewNamePrompt = 'New name:';
  SVittixDeleteSetPrompt = 'Delete filter set "%s"?';

  // Cell editors
  SVittixValidationError = 'Validation Error';
  SVittixSelectValue = 'Select Value';
  SVittixSelectItem = 'Select Item';
  SVittixTypeToFilter = 'Type to filter...';
  SVittixEditNumber = 'Edit Number';
  SVittixEditText = 'Edit Text';
  SVittixSelectDateTime = 'Select Date / Time';
  SVittixClear = 'Clear';
  SVittixValueRequired = 'A value is required for "%s".';
  SVittixValueTooLow = 'The value for "%s" must not be below %g.';
  SVittixValueTooHigh = 'The value for "%s" must not exceed %g.';
  SVittixEnterNumber = 'Enter a number (digits and one decimal separator).';
  SVittixWholeNumbersOnly = 'The field accepts whole numbers only.';

  // Grouping and master-detail
  SVittixGroupingPending = 'Grouping pending';
  SVittixGroupingFinishEdit = 'Finish editing to refresh groups';
  SVittixNullGroup = '(null)';
  SVittixInvalid = 'Invalid';
  SVittixNoGroupedRecords = 'No grouped records';
  SVittixGroupingError = 'Grouping: %s';
  SVittixGroupTotal = 'Total (%d)';
  SVittixMasterDetailPending = 'Master-detail pending';
  SVittixMasterDetailFinishEdit = 'Finish editing to refresh master-detail';
  SVittixNoDetailRecords = 'No detail records';
  SVittixNoMasterRecords = 'No master records';
  SVittixMasterDetailError = 'Master-detail: %s';

  // Pager and PDF
  SVittixPageFirst = 'First';
  SVittixPagePrevious = 'Previous';
  SVittixPageNext = 'Next';
  SVittixPageLast = 'Last';
  SVittixPageOf = 'Page %d of %d';
  SVittixPage = 'Page %d';
  SVittixPagingOff = 'Paging off';

  // Export dialog
  SVittixExportIncludeFooter = 'Include Footer';
  SVittixExportRows = 'Rows to export';
  SVittixScopeLoaded = 'Loaded view (existing behavior)';
  SVittixScopePage = 'Current page';
  SVittixScopeFiltered = 'Filtered dataset - all pages';
  SVittixScopeAll = 'Entire dataset - all pages';
  SVittixScopeSelected = 'Selected rows';
  SVittixFormatPDF = 'PDF (printable pages)';
  SVittixA4Portrait = 'A4 - portrait';
  SVittixA4Landscape = 'A4 - landscape';
  SVittixLetterPortrait = 'Letter - portrait';
  SVittixLetterLandscape = 'Letter - landscape';
  SVittixPreviewTruncated = '(Preview truncated - showing first 50 lines)';
  SVittixPreviewUnavailable = 'Preview not available for this format';
  SVittixPreviewPDF =
    'Save the PDF and open it in a PDF viewer to preview or print its ' +
    'pages.';
  SVittixFileNameRequired = 'Please specify a file name';
  SVittixExportedToClipboard = 'Data exported to clipboard successfully!';
  SVittixCancelExport = 'Cancel export?';
  SVittixPreparingPDF = 'Preparing PDF... %d of %d';
  SVittixExportingRecords = 'Exporting... %d of %d records';
  SVittixFormatText = 'Text';
  SVittixExportCompleted = 'Export completed successfully!';
  SVittixExportFile = 'File: %s';
  SVittixExportFailed = 'Export failed: %s';
  SVittixFileType = '%s Files';
  SVittixAllFiles = 'All Files';
  SVittixExportData = 'Export Data';
  SVittixExport = 'Export';
  SVittixTabFormat = 'Format && Destination';
  SVittixGroupFormat = ' Export Format ';
  SVittixFormatCSV = 'CSV (Comma-Separated Values)';
  SVittixFormatTSV = 'TSV (Tab-Separated Values)';
  SVittixFormatExcel = 'Excel (XLSX)';
  SVittixFormatHTML = 'HTML Table';
  SVittixFormatXML = 'XML Document';
  SVittixFormatJSON = 'JSON Array';
  SVittixGroupDestination = ' Destination ';
  SVittixSaveToFile = 'Save to File';
  SVittixCopyToClipboard = 'Copy to Clipboard';
  SVittixBrowse = 'Browse...';
  SVittixTabOptions = 'Options';
  SVittixGroupScope = ' Export Scope ';
  SVittixVisibleOnly = 'Export visible columns only';
  SVittixFilteredOnly = 'Export filtered rows only';
  SVittixIncludeHeaders = 'Include column headers';
  SVittixGroupFormatting = ' Data Formatting ';
  SVittixDateFormat = 'Date Format:';
  SVittixTimeFormat = 'Time Format:';
  SVittixCurrencyFormat = 'Currency Format:';
  SVittixTabPreview = 'Preview';
  SVittixExporting = 'Exporting...';
  SVittixExportHeading = 'Export Grid Data';
  SVittixExportSubheading = 'Choose format, configure options, and export your data';
  SVittixEnterFilePath = 'Enter file path...';
  // Paste
  SVittixPasteRejected = 'Nothing was pasted. Correct these cells and paste again:';
  SVittixPasteCellError = 'Row %d, %s: %s';
  SVittixPasteMoreErrors = '...and %d more';
  SVittixPasteColumn = 'Nothing was pasted. %s: %s';
  SVittixPasteReadOnly = 'this column does not accept pasted values.';
  SVittixPasteNotNumber = 'not a number.';
  SVittixPasteNotDate = 'not a valid date or time.';
  SVittixPasteNotBoolean = 'enter Yes or No.';
  SVittixPasteOutOfRange = 'the number is out of range.';
  SVittixPasteTooManyDecimals = 'at most %d decimal places are allowed.';
  SVittixPasteTooLong = 'at most %d characters are allowed.';
  SVittixPasteTooWide = 'Nothing was pasted. The copied cells need %d columns, but only %d are available from here.';
  SVittixPasteTooTall = 'Nothing was pasted. The copied cells need %d rows, but only %d are available from here.';
  SVittixPasteNoRow = 'There is no row to paste into.';
  SVittixPasteFinishEdit = 'Post or cancel the dataset edit before pasting';
  SVittixPasteGridReadOnly = 'This grid is read-only.';
  SVittixPasteNoBookmarks = 'This dataset does not support pasting several cells.';
  SVittixPastePaged = 'Pasting is not available while the grid scrolls over pages.';
  SVittixPasteUngroup = 'Turn off grouping or the master-detail view before pasting.';
  SVittixPasteStopped = 'Row %d could not be saved: %s'#13#10'Rows saved before it: %d. This row and those after it were not changed.';

implementation

end.

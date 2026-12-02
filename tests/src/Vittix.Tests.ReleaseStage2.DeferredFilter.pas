unit Vittix.Tests.ReleaseStage2.DeferredFilter;

interface

uses System.Classes, System.SysUtils, Data.DB, DUnitX.TestFramework,
  Vittix.DBGrid.ColumnInfo, Vittix.DBGrid.Filter.Engine;

type
  [TestFixture]
  TVittixReleaseStage2DeferredFilterTests = class
  private
    FData: TDataSet;
    FColumns: TVittixDBGridColumns;
    FPosts, FFilters: Integer;
    procedure Build(FireDAC, OriginalFiltered: Boolean);
    procedure OriginalFilter(Data: TDataSet; var Accept: Boolean);
    procedure Posted(Data: TDataSet);
  public
    [TearDown] procedure TearDown;
    [TestCase('CDS clear cancel edit','False,False,False,False')]
    [TestCase('CDS clear post edit','False,False,True,False')]
    [TestCase('CDS free cancel edit','False,True,False,False')]
    [TestCase('CDS free post edit','False,True,True,False')]
    [TestCase('CDS clear cancel insert','False,False,False,True')]
    [TestCase('CDS clear post insert','False,False,True,True')]
    [TestCase('CDS free cancel insert','False,True,False,True')]
    [TestCase('CDS free post insert','False,True,True,True')]
    [TestCase('FD clear cancel edit','True,False,False,False')]
    [TestCase('FD clear post edit','True,False,True,False')]
    [TestCase('FD free cancel edit','True,True,False,False')]
    [TestCase('FD free post edit','True,True,True,False')]
    [TestCase('FD clear cancel insert','True,False,False,True')]
    [TestCase('FD clear post insert','True,False,True,True')]
    [TestCase('FD free cancel insert','True,True,False,True')]
    [TestCase('FD free post insert','True,True,True,True')]
    procedure PendingCleanupPreservesApplicationHandlers(FireDAC, DestroyEngine, PostIt, Insert: Boolean);
    [TestCase('CDS','False')] [TestCase('FD','True')]
    procedure RepeatedPendingCleanupReusesHelper(FireDAC: Boolean);
    [TestCase('CDS','False')] [TestCase('FD','True')]
    procedure ClosingPendingSourceDoesNotPost(FireDAC: Boolean);
  end;

implementation

uses Datasnap.DBClient, FireDAC.Comp.Client;

procedure TVittixReleaseStage2DeferredFilterTests.Build(FireDAC, OriginalFiltered: Boolean);
begin
  FPosts:=0; FFilters:=0;
  if FireDAC then FData:=TFDMemTable.Create(nil) else FData:=TClientDataSet.Create(nil);
  FData.FieldDefs.Add('N',ftInteger);
  if FireDAC then TFDMemTable(FData).CreateDataSet else TClientDataSet(FData).CreateDataSet;
  FData.AppendRecord([1]); FData.AppendRecord([2]); FData.First;
  FData.OnFilterRecord:=OriginalFilter; FData.Filtered:=OriginalFiltered;
  FData.AfterPost:=Posted;
  FColumns:=TVittixDBGridColumns.Create(nil);
  with FColumns.Add do begin FieldName:='N'; HasFilter:=True; FilterText:='>0' end;
end;
procedure TVittixReleaseStage2DeferredFilterTests.TearDown;
begin FData.Free; FColumns.Free end;
procedure TVittixReleaseStage2DeferredFilterTests.OriginalFilter(Data: TDataSet; var Accept: Boolean);
begin Inc(FFilters); Accept:=Data.Fields[0].AsInteger>=0 end;
procedure TVittixReleaseStage2DeferredFilterTests.Posted(Data: TDataSet);
begin Inc(FPosts) end;
procedure TVittixReleaseStage2DeferredFilterTests.PendingCleanupPreservesApplicationHandlers(
  FireDAC, DestroyEngine, PostIt, Insert: Boolean);
var Engine: TVittixDBGridFilterEngine; State: TDataSetState;
  Expected, Actual: TFilterRecordEvent; ExpectedPost, ActualPost: TDataSetNotifyEvent;
begin
  Build(FireDAC,True); Engine:=TVittixDBGridFilterEngine.Create(FData,FColumns);
  try Engine.ApplyFilter;
    if Insert then FData.Append else FData.Edit; FData.Fields[0].AsInteger:=99; State:=FData.State;
    if DestroyEngine then FreeAndNil(Engine) else Engine.ClearFilter;
    Assert.AreEqual(State,FData.State); Assert.AreEqual(0,FPosts);
    if PostIt then FData.Post else FData.Cancel;
    Assert.AreEqual(dsBrowse,FData.State); Assert.IsTrue(FData.Filtered);
    if PostIt then Assert.AreEqual(1,FPosts) else Assert.AreEqual(0,FPosts);
    Expected:=OriginalFilter; Actual:=FData.OnFilterRecord;
    Assert.IsTrue((TMethod(Expected).Code=TMethod(Actual).Code) and (TMethod(Expected).Data=TMethod(Actual).Data));
    ExpectedPost:=Posted; ActualPost:=FData.AfterPost;
    Assert.IsTrue((TMethod(ExpectedPost).Code=TMethod(ActualPost).Code) and (TMethod(ExpectedPost).Data=TMethod(ActualPost).Data));
    FData.First; Assert.IsTrue(FFilters>0);
  finally Engine.Free end;
end;
procedure TVittixReleaseStage2DeferredFilterTests.RepeatedPendingCleanupReusesHelper(FireDAC: Boolean);
var Engine: TVittixDBGridFilterEngine; I, Components: Integer;
begin
  Build(FireDAC,False); Components:=-1;
  for I:=1 to 30 do
  begin
    Engine:=TVittixDBGridFilterEngine.Create(FData,FColumns);
    try Engine.ApplyFilter; FData.Edit; FData.Fields[0].AsInteger:=I; Engine.ClearFilter;
      Assert.AreEqual(dsEdit,FData.State);
    finally Engine.Free end;
    if Odd(I) then FData.Post else FData.Cancel;
    Assert.IsFalse(FData.Filtered); Assert.AreEqual(dsBrowse,FData.State);
    if Components<0 then Components:=FData.ComponentCount;
    Assert.AreEqual(Components,FData.ComponentCount,'Cleanup helpers grew per cycle');
  end;
  Assert.AreEqual(15,FPosts);
end;
procedure TVittixReleaseStage2DeferredFilterTests.ClosingPendingSourceDoesNotPost(FireDAC: Boolean);
var Engine: TVittixDBGridFilterEngine;
begin
  Build(FireDAC,False); Engine:=TVittixDBGridFilterEngine.Create(FData,FColumns);
  Engine.ApplyFilter; FData.Edit; FData.Fields[0].AsInteger:=99; Engine.Free;
  Assert.AreEqual(dsEdit,FData.State); FData.Close;
  Assert.AreEqual(0,FPosts); Assert.IsFalse(FData.Filtered);
end;

initialization
  TDUnitX.RegisterTestFixture(TVittixReleaseStage2DeferredFilterTests);
end.

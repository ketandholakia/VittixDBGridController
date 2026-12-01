// Generate a test-only frozen evaluator. Abort if production differs from B8.
const fs = require('fs');
const path = require('path');
const cp = require('child_process');
const root = path.resolve(__dirname, '../../..');
const relative = 'source/Vittix.DBGrid.Filter.Engine.pas';
const normalize = s => s.replace(/\r\n/g, '\n');
let source = normalize(fs.readFileSync(path.join(root, relative), 'utf8'));
const baseline = normalize(cp.execFileSync('git', ['show', 'cf5ede9:' + relative], {cwd: root, encoding:'utf8'}));
if (source !== baseline) throw new Error('Production filter differs from approved B8 baseline');
function replaceOnce(before, after) {
  if (!source.includes(before)) throw new Error('Missing prototype patch anchor: ' + before);
  source = source.replace(before, after);
}
replaceOnce('unit Vittix.DBGrid.Filter.Engine;', 'unit B9.FilterPrototype;\n// GENERATED TEST-ONLY B8 CLONE. See Prepare-Prototype.cjs.');
replaceOnce('  Data.FmtBcd,', '  Data.FmtBcd,\n  B9.FastMath,');
replaceOnce('    HasExactNeedle, HasExactRange: Boolean;', '    HasExactNeedle, HasExactRange: Boolean;\n    FastNeedle, FastLow, FastHigh: TB9Operand;');
replaceOnce('    FNumericMode: TVittixFilterNumericMode;', '    FNumericMode: TVittixFilterNumericMode;\n    FPrototypeMode: Integer;\n    FComparisons, FConversions, FFallbacks: Int64;');
replaceOnce('    function MatchExactNumeric(const ACond: TVittixCompiledFilterCondition): Boolean;', '    function MatchExactNumeric(const ACond: TVittixCompiledFilterCondition): Boolean;\n    function MatchExactNumericReference(const ACond: TVittixCompiledFilterCondition): Boolean;');
replaceOnce('    property NumericMode: TVittixFilterNumericMode', `    property PrototypeMode: Integer read FPrototypeMode write FPrototypeMode;
    property Comparisons: Int64 read FComparisons;
    property Conversions: Int64 read FConversions;
    property Fallbacks: Int64 read FFallbacks;
    property NumericMode: TVittixFilterNumericMode`);
const endCompile = '\n  Result := True;\nend;\n\nprocedure TVittixDBGridFilterEngine.RebuildCompiledGroups;';
replaceOnce(endCompile, `
  if ACompiled.HasExactNeedle then ACompiled.FastNeedle:=CompileOperand(ACompiled.ExactNeedle);
  if ACompiled.HasExactRange then begin
    ACompiled.FastLow:=CompileOperand(ACompiled.ExactLow);
    ACompiled.FastHigh:=CompileOperand(ACompiled.ExactHigh);
  end;
  Result := True;
end;

procedure TVittixDBGridFilterEngine.RebuildCompiledGroups;`);
const marker = 'function TVittixDBGridFilterEngine.MatchExactNumeric(\n';
replaceOnce(marker, 'function TVittixDBGridFilterEngine.MatchExactNumericReference(\n');
const wrapper = `function TVittixDBGridFilterEngine.MatchExactNumeric(
  const ACond: TVittixCompiledFilterCondition): Boolean;
var Value:Int64; Decimal:TBcd; Units:Int64; Scale,LowComparison,HighComparison:Integer;
  Fast:Boolean;
begin
  if TVittixDBGridDiagnostics.Enabled then Inc(FComparisons);
  Result:=False;
  if ACond.Field.IsNull then Exit;
  try
  Fast:=False; LowComparison:=0; HighComparison:=0;
  if (FPrototypeMode in [1,2,4]) and
    (ACond.Field.DataType in [ftShortint,ftByte,ftSmallint,ftWord,ftInteger,ftLongWord,ftLargeint,ftAutoInc]) then
  begin
    Value:=ACond.Field.AsLargeInt;
    if ACond.HasExactNeedle then LowComparison:=CompareInt(Value,ACond.FastNeedle)
    else begin LowComparison:=CompareInt(Value,ACond.FastLow); HighComparison:=CompareInt(Value,ACond.FastHigh); end;
    Fast:=True;
  end
  else if (FPrototypeMode in [2,3,4]) and (ACond.Field.DataType in [ftBCD,ftFMTBcd]) then
  begin
    if FPrototypeMode in [3,4] then begin
      if not ReadValidatedBcd(ACond.Field,Decimal) then
        raise EVittixExactFilterError.Create('Invalid exact source in validated-reader prototype');
    end else if not TryGetFieldBcd(ACond.Field,Decimal) then
      raise EVittixExactFilterError.Create('Invalid exact source in test-only prototype');
    Fast:=False;
    if FPrototypeMode=2 then begin
      if TVittixDBGridDiagnostics.Enabled then Inc(FConversions);
      Fast:=DecodeUnits(Decimal,Units,Scale);
    end;
    if Fast then
      if ACond.HasExactNeedle then Fast:=CompareScaled(Units,Scale,ACond.FastNeedle,LowComparison)
      else Fast:=CompareScaled(Units,Scale,ACond.FastLow,LowComparison) and
        CompareScaled(Units,Scale,ACond.FastHigh,HighComparison);
    if not Fast then begin
      // Original source has already been validated; retain bounded TBcd
      // comparisons without rereading or skipping representation validation.
      if TVittixDBGridDiagnostics.Enabled then Inc(FFallbacks);
      if ACond.HasExactNeedle then LowComparison:=BcdCompare(Decimal,ACond.ExactNeedle)
      else begin LowComparison:=BcdCompare(Decimal,ACond.ExactLow); HighComparison:=BcdCompare(Decimal,ACond.ExactHigh); end;
      Fast:=True;
    end;
  end;
  if not Fast then begin
    if TVittixDBGridDiagnostics.Enabled then begin
      Inc(FFallbacks);
      if ACond.Field.DataType in [ftShortint,ftByte,ftSmallint,ftWord,ftInteger,ftLongWord,ftLargeint,ftAutoInc] then Inc(FConversions);
    end;
    Exit(MatchExactNumericReference(ACond));
  end;
  case ACond.Mode of
    vfmGreaterThan: Result:=LowComparison>0;
    vfmGreaterOrEqual: Result:=LowComparison>=0;
    vfmLessThan: Result:=LowComparison<0;
    vfmLessOrEqual: Result:=LowComparison<=0;
    vfmBetween: Result:=(LowComparison>=0) and (HighComparison<=0);
    vfmNotBetween: Result:=(LowComparison<0) or (HighComparison>0);
  end;
  except on E:Exception do
    raise EVittixExactFilterError.CreateFmt('Test-only exact comparison failed: %s',[E.Message]);
  end;
end;

`;
replaceOnce('function TVittixDBGridFilterEngine.MatchExactNumericReference(\n', wrapper + 'function TVittixDBGridFilterEngine.MatchExactNumericReference(\n');
const out = path.join(root, 'build/b9-generated');
fs.mkdirSync(out, {recursive:true});
fs.writeFileSync(path.join(out, 'B9.FilterPrototype.pas'), source);
console.log('Generated test-only evaluator from cf5ede9; production unchanged.');
function decimal(text) {
  const negative = text.startsWith('-');
  const [whole, fraction=''] = text.replace(/^[-+]/,'').split('.');
  return {units:BigInt(whole+fraction)*(negative?-1n:1n), scale:fraction.length};
}
function comparison(a,b) {
  a=decimal(a);b=decimal(b);
  const left=a.units*10n**BigInt(b.scale), right=b.units*10n**BigInt(a.scale);
  return left<right?-1:left>right?1:0;
}
const values=['-9223372036854775808','9223372036854775807','-9007199254740993',
  '-9007199254740992','9007199254740991','9007199254740992','9007199254740993','-11','-10','0','10','11'];
let seed=12345n;
for(let i=0;i<32;i++){seed=(seed*6364136223846793005n+1442695040888963407n)&((1n<<64n)-1n);values.push(BigInt.asIntN(64,seed).toString());}
const operands=[...values.slice(0,12),'-9223372036854775809','9223372036854775808',
  '-10.5','10.5','-0.0000000000000000000000000001','0.0000000000000000000000000001','9'.repeat(63)];
const scaled=['-922337203685477.5808','922337203685477.5807','-1.00000001','0','1.2345','1.23456789',
  '123456789012345678901234567890.12345678','0.0000000000000000000000000001'];
const pairs=(as,bs)=>as.flatMap(value=>bs.map(operand=>({value,operand,comparison:comparison(value,operand)})));
fs.writeFileSync(path.join(out,'oracles.json'),JSON.stringify({oracle:'independent JavaScript BigInt rational cross multiplication',
  integral:pairs(values,operands),scaled:pairs(scaled,[...scaled,'1.23450000','-1.23456789'])},null,2));

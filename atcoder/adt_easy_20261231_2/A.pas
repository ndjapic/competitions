program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #dictionary
uses
	Generics.Collections;
var
	s: string;
	ans: int32;
	d: TDictionary<string, int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	d := TDictionary<string, int32>.Create;

	d.AddOrSetValue('tourist', 3858);
	d.AddOrSetValue('ksun48', 3679);
	d.AddOrSetValue('Benq', 3658);
	d.AddOrSetValue('Um_nik', 3648);
	d.AddOrSetValue('apiad', 3638);
	d.AddOrSetValue('Stonefeang', 3630);
	d.AddOrSetValue('ecnerwala', 3613);
	d.AddOrSetValue('mnbvmar', 3555);
	d.AddOrSetValue('newbiedmy', 3516);
	d.AddOrSetValue('semiexp', 3481);

	readln(s);
	if d.TryGetValue(s, ans) then Writeln(ans);
	d.Free;
end.

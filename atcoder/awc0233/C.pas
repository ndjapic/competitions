program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #custom #sort
uses
	Generics.Defaults, Generics.Collections, Math;
type
	TRunner = record
		s, f: int32;
	end;
var
	n, i, mx, ans: int32;
	runner: TRunner;
	runners: TList<TRunner>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function CompareRunners(constref l, r: TRunner): Integer;
begin
	Result := CompareValue(l.s, r.s);
	if Result = 0 then
		Result := CompareValue(l.f, r.f);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	readln(n);

	runners := TList<TRunner>.Create;
	for i := 0 to n-1 do begin
		readln(runner.s, runner.f);
		runners.Add(runner);
		runners.Exchange(i, Random(i+1));
	end;
	runners.Sort(TComparer<TRunner>.Construct(CompareRunners));

	ans := 0;
	mx := 0;

	for runner in runners do begin
		if runner.f < mx then inc(ans);
		mx := max(mx, runner.f);
	end;

	runners.Free;
	writeln(ans);
end.

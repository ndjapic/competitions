program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #WA #dictionary #sort #keys
uses
	Generics.Collections, Generics.Defaults, Math;
var
	n, m, i, j, a: int32;
	b, k, s: int64;
	d: TDictionary<int32, int64>;
	KeysList: TList<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	readln(n, k);
	d := TDictionary<int32, int64>.Create;

	for i := 1 to n do begin
		readln(a, b);
		if not d.TryGetValue(a, s) then s := 0;
		d.AddOrSetValue(a, s+b);
	end;

	KeysList := TList<int32>.Create;
	for a in d.Keys do KeysList.Add(a);

	KeysList.Sort;

	m := KeysList.Count;
	s := 0;
	j := m;
	while (j > 0) and (s <= k) do begin
		dec(j);
		a := KeysList[j];
		if d.TryGetValue(a, b) then inc(s, b);
	end;

	if j <= 0 then a := 0;
	writeln(a+1);
	KeysList.Free;
	d.Free;
end.

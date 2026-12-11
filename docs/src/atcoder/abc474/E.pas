program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #custom #sort
uses
	Generics.Defaults, Generics.Collections, Math;
const
	NN = 100 * 1000;
var
	notc, tci, n, i, o: int32;
	ans: int64;
	a, b: array [0 .. NN] of int32;
	p: TList<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function CustomCompare(constref l, r: int32): Integer;
begin
	Result := CompareValue(a[r], a[l]);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	p := TList<int32>.Create;
	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		p.Clear;
		ans := 0;

		for i := 1 to n do begin
			readln(a[i], b[i]);
			dec(a[i], b[i]);
			inc(ans, b[i]);
			p.add(i);
			p.Exchange(i-1, random(i));
		end;
		p.Sort(TComparer<int32>.Construct(CustomCompare));

		for o := n div 2 to n-1 do inc(ans, a[p[o]]);
		writeln(ans);

	end;
	p.free;
end.

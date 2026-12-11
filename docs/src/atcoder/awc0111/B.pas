program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	Generics.Defaults, Generics.Collections, Math;
var
	n, m, k: int32;
	mx, p, q, g: int64;
	s: TList<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function ReadAndSort(n: int32): TList<int32>;
var
	i: int32;
	x: int32;
begin
	Result := TList<int32>.Create;
	Result.Capacity := n;
	for i := 0 to n-1 do begin
		Read(x);
		Result.Add(x);
		Result.Exchange(i, Random(i+1));
	end;
	ReadLn;
	Result.Sort;
end;

function gcd(a, b: int64): int64;
begin
    if b = 0 then
        gcd := a
    else
        gcd := gcd(b, a mod b);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	readln(n, m);
	s := ReadAndSort(m);

	mx := s[0] + n - s[m-1];
	for k := 1 to m-1 do mx := max(mx, s[k] - s[k-1]);

	p := (n - mx + 1) div 2 * 360;
	q := n;
	g := gcd(p, q);
	p := p div g;
	q := q div g;

	writeln(p, '/', q);
	s.Free;
end.

program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #default #sort
uses
	Generics.Collections,
	Generics.Defaults;
var
	n, d, i, x, dis: int32;
	ans: int64;
	a: TList<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	readln(n, d);
	a := TList<int32>.Create;

	for i := 0 to n-1 do begin
		read(x);
		a.Add(x);
		a.Exchange(i, Random(i+1));
	end;
	readln;
	a.Sort;

	ans := 0;
	for i := 1 to n-1 do begin
		dis := a[i] - a[i-1];
		if dis > d then inc(ans, dis);
	end;

	writeln(ans);
	a.Free;
end.

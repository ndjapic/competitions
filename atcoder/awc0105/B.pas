program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections,
	generics.defaults;
var
	n, i, x: int32;
	p: int64;
	s: tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n, p);

	s := tlist<int32>.create;
	for i := 0 to n-1 do begin
		read(x);
		s.add(x);
		s.exchange(i, random(i+1));
	end;
	readln;
	s.sort;

	i := 0;
	while (i < n) and (s[i] <= p) do begin
		dec(p, s[i]);
		inc(i);
	end;

	writeln(i);
end.

program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #graph #tree #parent
const
	NN = 500 * 1000;
var
	n, i: int32;
	p: array [2 .. NN] of int32;
	v, s: array [1 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	s[1] := 0;
	for i := 2 to n do begin
		read(p[i]);
		s[i] := 0;
	end;
	readln;

	read(v[1]);
	for i := 2 to n do begin
		read(v[i]);
		inc(s[p[i]], v[i]);
	end;
	readln;

	i := 1;
	while (i <= n) and (s[i] <= v[i]) do inc(i);

	if i > n then
		writeln('Yes')
	else
		writeln('No');
end.

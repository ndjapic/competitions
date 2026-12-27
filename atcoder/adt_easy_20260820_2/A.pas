program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i1, i2, i3: int8;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);
	readln(s);

	i1 := 1;
	while s[i1] <> '|' do inc(i1);

	i2 := 1;
	while s[i2] <> '*' do inc(i2);

	i3 := i1 + 1;
	while s[i3] <> '|' do inc(i3);

	if (i1 < i2) and (i2 < i3) then
		writeln('in')
	else
		writeln('out');
end.

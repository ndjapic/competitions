program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	a, b, c, d: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(a, b, c, d);

	inc(b, 60 * a);
	inc(d, 60 * c);

	if b <= d then
		writeln('Takahashi')
	else
		writeln('Aoki');
end.
